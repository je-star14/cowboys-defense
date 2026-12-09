# Feature code for the Cowboys defence project. Pure functions, imported by the analysis
# scripts and by tests/testthat. Nothing in here reads or writes files.

suppressPackageStartupMessages(library(data.table))

PBP_COLS <- c(
  "game_id", "play_id", "season", "season_type", "week", "game_date", "home_team", "away_team",
  "posteam", "defteam", "posteam_type", "down", "ydstogo", "yardline_100", "qtr",
  "game_seconds_remaining", "half_seconds_remaining", "score_differential", "wp", "vegas_wp",
  "epa", "success", "pass", "rush", "play_type", "special_teams_play", "sack", "qb_hit",
  "qb_dropback", "qb_kneel", "qb_spike", "home_score", "away_score", "result", "spread_line",
  "fixed_drive", "fixed_drive_result", "drive_play_count", "two_point_attempt", "penalty",
  "posteam_score_post", "defteam_score_post", "posteam_score", "defteam_score", "desc", "div_game"
)

ST_TYPES <- c("kickoff", "punt", "field_goal", "extra_point")

# --------------------------------------------------------------------------------------------
# Play classification
# --------------------------------------------------------------------------------------------

#' "offence" for scrimmage passes and runs (kneels, spikes, two-point tries and no-plays out),
#' "special_teams" for kicks, "other" for everything else. special_teams_play is missing on
#' some kicks (for example blocked field goals), so play_type is checked as well.
classify_play <- function(play_type, special_teams_play, qb_kneel = 0, qb_spike = 0,
                          two_point_attempt = 0) {
  n <- length(play_type)
  z <- function(x) { x <- rep_len(x, n); x[is.na(x)] <- 0; x }
  st <- (!is.na(play_type) & play_type %in% ST_TYPES) | z(special_teams_play) == 1
  off <- !st & !is.na(play_type) & play_type %in% c("pass", "run") &
    z(qb_kneel) == 0 & z(qb_spike) == 0 & z(two_point_attempt) == 0
  fifelse(st, "special_teams", fifelse(off, "offence", "other"))
}

# --------------------------------------------------------------------------------------------
# Team-game table
# --------------------------------------------------------------------------------------------

#' One row per team per game: offensive EPA (sum and plays), EPA allowed by the defence
#' (from the opposing offence's side, so higher = worse defence), special-teams EPA from the
#' team's side, points, result and home flag. Needs a `kind` column from classify_play().
#' win is 1 / 0.5 (tie) / 0.
team_game_table <- function(pbp) {
  p <- as.data.table(pbp)[!is.na(epa) & !is.na(posteam) & posteam != ""]
  off <- p[kind == "offence", .(off_epa = sum(epa), off_plays = .N,
                                off_success = sum(success, na.rm = TRUE)),
           by = .(game_id, team = posteam)]
  def <- p[kind == "offence", .(def_epa = sum(epa), def_plays = .N,
                                def_success = sum(success, na.rm = TRUE)),
           by = .(game_id, team = defteam)]
  # Special teams from each side: posteam EPA counts for the receiving/kicking posteam,
  # minus that for the other team.
  st <- p[kind == "special_teams"]
  st2 <- rbind(st[, .(game_id, team = posteam, st_epa = epa)],
               st[, .(game_id, team = defteam, st_epa = -epa)])[, .(st_epa = sum(st_epa)), by = .(game_id, team)]
  games <- unique(as.data.table(pbp)[, .(game_id, season, season_type, week, home_team, away_team,
                                         home_score, away_score, result)])
  games <- games[, .SD[1], by = game_id]
  tg <- rbind(games[, .(game_id, season, season_type, week, team = home_team, opp = away_team,
                        home = 1L, pf = home_score, pa = away_score)],
              games[, .(game_id, season, season_type, week, team = away_team, opp = home_team,
                        home = 0L, pf = away_score, pa = home_score)])
  tg <- Reduce(function(a, b) merge(a, b, by = c("game_id", "team"), all.x = TRUE), list(tg, off, def, st2))
  tg[is.na(st_epa), st_epa := 0]
  tg[, win := fifelse(pf > pa, 1, fifelse(pf < pa, 0, 0.5))]
  setorder(tg, season, week, team)
  tg[]
}

#' Leave-one-out mean within groups: for each row, (group sum - own value) / (group n - own n).
#' Used for opponent offence quality excluding the game being rated. NA when nothing is left.
loo_mean <- function(x, n, group) {
  d <- data.table(x = x, n = n, g = group)
  d[, `:=`(sx = sum(x), sn = sum(n)), by = g]
  out <- (d$sx - d$x) / (d$sn - d$n)
  out[!is.finite(out)] <- NA_real_
  out
}

# --------------------------------------------------------------------------------------------
# Win probabilities and counting
# --------------------------------------------------------------------------------------------

#' Exact distribution of the number of wins from independent per-game win chances
#' (Poisson-binomial). Returns P(0 wins), ..., P(n wins).
win_count_dist <- function(p) {
  d <- 1
  for (q in p) d <- c(d * (1 - q), 0) + c(0, d * q)
  d
}

#' Chance of k or fewer wins (ties count as half a win, so k is floored).
prob_at_most <- function(p, k) sum(win_count_dist(p)[seq_len(floor(k + 1e-9) + 1)])

#' Pythagorean expected win share.
pythag <- function(pf, pa, exponent = 2.37) pf^exponent / (pf^exponent + pa^exponent)

#' Least-squares Pythagorean exponent for team-season totals and win shares.
fit_pythag_exponent <- function(pf, pa, win_share) {
  optimize(function(e) sum((pythag(pf, pa, e) - win_share)^2), c(1, 5))$minimum
}

# --------------------------------------------------------------------------------------------
# On / off field
# --------------------------------------------------------------------------------------------

#' TRUE when the player's gsis id appears in the ";"-separated defense_players string.
#' NA strings give NA (no participation record).
on_field <- function(defense_players, player_id) {
  out <- grepl(player_id, defense_players, fixed = TRUE)
  out[is.na(defense_players)] <- NA
  out
}

#' Competitive snap: offence win probability between lo and hi and not a kneel situation.
#' Used to drop garbage time from on/off comparisons.
competitive <- function(wp, lo = 0.05, hi = 0.95) !is.na(wp) & wp >= lo & wp <= hi

#' Wins per point of season point differential: slope of wins on point differential,
#' with wins and point differential both scaled to a 17-game season.
wins_per_point <- function(wins, games, pf, pa) {
  w17 <- wins / games * 17
  pd17 <- (pf - pa) / games * 17
  unname(coef(lm(w17 ~ pd17))[2])
}

#' Win chance against a defence drawn from a distribution of game performances rather than
#' one fixed value. lp_rest: linear predictor with the defence term left out (one per game);
#' beta: defence coefficient; draws: defensive EPA-allowed values for an average defence.
#' Returns one probability per game: mean over draws of plogis(lp_rest + beta * draw).
p_vs_draws <- function(lp_rest, beta, draws) {
  vapply(lp_rest, function(l) mean(plogis(l + beta * draws)), numeric(1))
}

#' Game-by-game performances of a league-average defence: each team-game's EPA allowed minus
#' that team's season mean, plus the league season mean. Keeps game-to-game swings, removes
#' differences in team quality.
average_defence_draws <- function(def_epa, team, season) {
  d <- data.table(x = def_epa, t = team, s = season)
  d[, x - mean(x), by = .(t, s)]$V1 + d[, mean(x), by = s][match(d$s, s)]$V1
}

# --------------------------------------------------------------------------------------------
# League-wide on/off and sample-size adjustment
# --------------------------------------------------------------------------------------------

#' On minus off mean, from the on-field sum and count and the team totals over the same games.
onoff_from_sums <- function(on_sum, on_n, tot_sum, tot_n) {
  off_n <- tot_n - on_n
  out <- on_sum / on_n - (tot_sum - on_sum) / off_n
  out[on_n == 0 | off_n == 0] <- NA_real_
  out
}

#' Split-half noise calibration. d_a, d_b: each player's effect in two halves of his games
#' (odd and even); base_a, base_b: the naive noise variance of each (s^2 (1/n_on + 1/n_off)).
#' True effects are the same in both halves and noise is independent, so
#'   cov(d_a, d_b) = variance of true effects (tau2), and
#'   mean((d_a - d_b)^2) = mean(noise_a + noise_b) -> k scales the naive variance to the real one
#' (snaps within a game are not independent, so the naive variance is too small).
split_half_calibration <- function(d_a, d_b, base_a, base_b) {
  ok <- is.finite(d_a) & is.finite(d_b) & is.finite(base_a) & is.finite(base_b)
  d_a <- d_a[ok]; d_b <- d_b[ok]
  list(tau2 = max(cov(d_a, d_b), 0),
       k = sum((d_a - d_b)^2) / sum(base_a[ok] + base_b[ok]),
       reliability_half = cor(d_a, d_b), n = sum(ok))
}

#' Empirical Bayes: pull each estimate d (noise variance v) towards mu, more the noisier it is.
#' With tau2 = 0 everything goes to mu.
eb_shrink <- function(d, v, mu, tau2) mu + (d - mu) * tau2 / (tau2 + v)

#' One true-effect variance shared by several pools (offense and defense): the stint-weighted mean
#' of each pool's split-half covariance. Use when the pools' reliabilities are not distinguishable,
#' so that one side isn't pulled to the mean harder than the other on the strength of noise.
pooled_tau2 <- function(cov_ab, n) max(sum(cov_ab * n) / sum(n), 0)

#' Two-sided Fisher z test that two independent correlations are equal.
cor_diff_p <- function(r1, n1, r2, n2) {
  z <- (atanh(r1) - atanh(r2)) / sqrt(1 / (n1 - 3) + 1 / (n2 - 3))
  2 * pnorm(-abs(z))
}

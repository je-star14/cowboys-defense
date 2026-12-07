# Model helpers for the on/off analysis (fit models, so kept apart from the pure features).

suppressPackageStartupMessages(library(data.table))

#' Add the situation columns the on/off models control for.
add_situation <- function(d) {
  d[, `:=`(down_f = factor(down), log_togo = log(pmax(ydstogo, 1)),
           field_bin = cut(yardline_100, c(0, 5, 10, 20, 40, 60, 80, 100), include.lowest = TRUE),
           score_c = pmax(pmin(score_differential, 21), -21), qtr_f = factor(pmin(qtr, 5)),
           wp_c = fifelse(is.na(wp), 0.5, wp), late_half = as.integer(half_seconds_remaining <= 120))]
  # Snap number within the drive: rotation snaps come late in long drives, which are drives the
  # defence is already losing, so leaving this out would make every off-field snap look worse.
  setorder(d, game_id, play_id)
  d[, drive_play := seq_len(.N), by = .(game_id, fixed_drive)]
  d[, log_drive_play := log(drive_play)]
  d[]
}

SITUATION <- "down_f + log_togo + field_bin + score_c + qtr_f + wp_c + late_half + log_drive_play"

#' On/off effect from a linear model. type: "raw" (on only), "controls" (situation + opponent
#' offence quality), "within" (situation + game fixed effects, so each game is compared with
#' itself). Returns the coefficient on `on` (on minus off, same units as the outcome).
onoff_fit <- function(d, outcome, type = c("within", "controls", "raw")) {
  type <- match.arg(type)
  rhs <- switch(type, raw = "on", controls = paste("on +", SITUATION, "+ off_quality"),
                within = paste("on +", SITUATION, "+ factor(game_id)"))
  d <- d[!is.na(get(outcome))]
  if (type == "controls") d <- d[!is.na(off_quality)]
  if (length(unique(d$on)) < 2) return(NA_real_)
  unname(coef(lm(as.formula(paste(outcome, "~", rhs)), d))["onTRUE"])
}

#' Game-block bootstrap of onoff_fit: resample whole games with replacement.
onoff_boot <- function(d, outcome, type = "within", B = 300, seed = 2026) {
  set.seed(seed)
  games <- unique(d$game_id)
  idx <- split(seq_len(nrow(d)), d$game_id)
  vapply(seq_len(B), function(b) {
    g <- sample(games, length(games), TRUE)
    dd <- d[unlist(idx[g], use.names = FALSE)]
    # Duplicated games need distinct ids for the fixed effects.
    dd[, game_id := paste0(game_id, "_", rep(seq_along(g), lengths(idx[g])))]
    onoff_fit(dd, outcome, type)
  }, numeric(1))
}

#' League-wide same-game on/off for every player on one side of the ball.
#' dp: snaps with epa, wp, the situation columns, game_id, a team column and a players column
#' (";"-separated gsis ids). Competitive snaps only should be passed in.
#' EPA is residualised on situation, demeaned within each team-game, then each player's gap is
#' on minus off within the games he played. Gaps are adjusted for sample size (empirical Bayes,
#' prior = the average stint's gap, noise scale and true spread from odd v even games).
#' Returns list(table = one row per player-team stint, cal = calibration row).
league_onoff <- function(dp, team_col, players_col, min_on = 1500, min_off = 200) {
  dp <- copy(dp)
  setnames(dp, c(team_col, players_col), c("tm", "plist"))
  fit <- lm(as.formula(paste("epa ~", SITUATION)), dp)
  dp[, r := epa - predict(fit, dp)]
  dp[, r := r - mean(r), by = .(game_id, tm)]
  s_r <- sd(dp$r)
  dp[, row := .I]
  tot <- dp[, .(tot_n = .N, tot_sum = sum(r), season = season[1], week = week[1]), by = .(game_id, tm)]
  long <- dp[, .(pid = unlist(strsplit(plist, ";", fixed = TRUE))), by = row]
  long <- merge(long, dp[, .(row, game_id, tm, r)], by = "row")
  pg <- long[, .(on_n = .N, on_sum = sum(r)), by = .(pid, game_id, tm)]
  pg <- merge(pg, tot, by = c("game_id", "tm"))
  setorder(pg, pid, tm, season, week)
  pg[, half := c("a", "b")[(seq_len(.N) - 1) %% 2 + 1], by = .(pid, tm)]
  agg <- function(x, keys) x[, .(on_n = sum(on_n), on_sum = sum(on_sum), tot_n = sum(tot_n),
                                 tot_sum = sum(tot_sum), games = .N, seasons = uniqueN(season),
                                 first = min(season), last = max(season)), by = keys]
  full <- agg(pg, c("pid", "tm"))
  full[, `:=`(off_n = tot_n - on_n, gap = onoff_from_sums(on_sum, on_n, tot_sum, tot_n))]
  full <- full[on_n >= min_on & off_n >= min_off]
  halves <- agg(pg, c("pid", "tm", "half"))[, gap := onoff_from_sums(on_sum, on_n, tot_sum, tot_n)]
  halves[, base := s_r^2 * (1 / on_n + 1 / (tot_n - on_n))]
  hw <- dcast(halves, pid + tm ~ half, value.var = c("gap", "base"))
  full <- merge(full, hw, by = c("pid", "tm"), all.x = TRUE)
  cal <- split_half_calibration(full$gap_a, full$gap_b, full$base_a, full$base_b)
  mu <- mean(full$gap)
  full[, v := cal$k * s_r^2 * (1 / on_n + 1 / off_n)]
  full[, adjusted := eb_shrink(gap, v, mu, cal$tau2)]
  full[, vs_typical := adjusted - mu]
  setnames(full, "tm", "team")
  list(table = full[], cal = data.table(stints = nrow(full), typical_gap = mu, true_sd = sqrt(cal$tau2),
                                        noise_scale_k = cal$k, half_reliability = cal$reliability_half))
}

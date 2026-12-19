# Ridge plus-minus with a stats-based pull (version C), tested against the role pull (version B, in 10).
#
# B pulls each player towards typical for his position and playing time. C also uses his own credited
# stats per snap, which the on-field model cannot see: sacks, QB hits, tackles for loss, passes defensed,
# interceptions and forced fumbles on defense; targets, receiving EPA, carries and rushing EPA on offense.
# Two players always on the field together share their plays, but not their sacks or targets, so this is
# the standard way to separate them. Rates are pulled towards the position average (500 snaps' worth)
# so a short stint cannot carry an extreme rate. Stats come from training games only inside the
# cross-validation (the held-out games' plays never reach the prior). Same folds as 10.
#
# Outputs: ridge_stats_cv.csv, ridge_stats_reliability.csv, player_leaderboard_ridge_stats.csv,
#          ridge_stats_vs_role.csv, player_leaderboard_ridge_stats.png

source(file.path("R", "analysis_helpers.R"))
source(file.path("R", "models.R"))
suppressPackageStartupMessages({ library(Matrix); library(glmnet) })

snaps <- readRDS(file.path(PROC, "def_plays.rds"))
players <- readRDS(PLAYERS_FILE)
ppw <- fread(file.path(OUT, "conversion_rates.csv"))$points_per_win
onoff <- fread(file.path(OUT, "player_leaderboard_corrected.csv"))

d <- snaps[competitive(wp, WP_LO, WP_HI) & !is.na(epa) & nzchar(offense_players) & nzchar(defense_players)]
d <- d[complete.cases(d[, .(down_f, log_togo, field_bin, score_c, qtr_f, wp_c, late_half, log_drive_play)])]
d[, row := .I]
cat("Plays:", nrow(d), "\n")

# ---- Design matrix: situation + season (not pulled in) and one column per player-team stint -------
long <- rbind(d[, .(pid = unlist(strsplit(offense_players, ";", fixed = TRUE))), by = .(row, team = posteam)][, side := "Offense"],
              d[, .(pid = unlist(strsplit(defense_players, ";", fixed = TRUE))), by = .(row, team = defteam)][, side := "Defense"])
long[, key := paste(side, pid, team, sep = "|")]
stints <- long[, .(on_n = .N, games = uniqueN(d$game_id[row])), by = .(key, side, pid, team)]
long[, j := match(key, stints$key)]
Xp <- sparseMatrix(i = long$row, j = long$j, x = 1, dims = c(nrow(d), nrow(stints)))
Xs <- sparse.model.matrix(as.formula(paste("~", SITUATION, "+ factor(season)")), d)[, -1, drop = FALSE]
X <- cbind(Xs, Xp)
pf <- c(rep(0, ncol(Xs)), rep(1, ncol(Xp)))
pcols <- ncol(Xs) + seq_len(ncol(Xp))
y <- d$epa
cat("Stints in the model:", nrow(stints), "\n")

# Position groups for the role prior.
pos <- players[, .(pid = gsis_id, name = display_name, position)]
stints[, col := .I]
stints <- merge(stints, pos[!duplicated(pid)], by = "pid", all.x = TRUE)
setorder(stints, col)
stints[, group := fcase(position == "QB", "QB", position %in% c("RB", "FB"), "RB", position == "WR", "WR",
                        position == "TE", "TE", position %in% c("OT", "T", "G", "C", "OL"), "OL",
                        position %in% c("DE", "DT", "NT", "DL"), "DL", position %in% c("LB", "OLB", "ILB", "MLB"), "LB",
                        position %in% c("CB", "DB", "S", "FS", "SS", "SAF"), "DB", default = "Other")]
stints[, log_snaps := log(on_n)]
stopifnot(nrow(stints) == ncol(Xp), identical(stints$col, seq_len(ncol(Xp))))


PLAYS <- c(2000, 3000, 5000, 7500, 10000, 15000)
BASE <- 5000   # plain-ridge strength used to fit the priors (chosen in 10)
ctl <- list(thresh = 1e-9, maxit = 1e6)
gfit <- function(rows, lam_plays, offset = NULL)
  glmnet(X[rows, ], y[rows], alpha = 0, penalty.factor = pf, standardize = FALSE,
         lambda = sort(lam_plays / length(rows), decreasing = TRUE), offset = offset, control = ctl)
beta_at <- function(f, rows, plays) as.numeric(coef(f, s = plays / length(rows)))[-1][pcols]
mse <- function(a, b) mean((a - b)^2)

# ---- Credited stats, one row per credit --------------------------------------------------------------
credit_file <- file.path(RAW, sprintf("pbp_credit_%d_%d.rds", min(PART_SEASONS), max(PART_SEASONS)))
if (!file.exists(credit_file)) {   # who got each sack, hit, breakup, target and carry (not in fetch_data.R)
  CREDIT_COLS <- c("game_id", "play_id", "season", "posteam", "defteam", "epa", "play_type", "complete_pass",
                   "sack_player_id", "half_sack_1_player_id", "half_sack_2_player_id", "qb_hit_1_player_id",
                   "qb_hit_2_player_id", "tackle_for_loss_1_player_id", "tackle_for_loss_2_player_id",
                   "pass_defense_1_player_id", "pass_defense_2_player_id", "interception_player_id",
                   "forced_fumble_player_1_player_id", "receiver_player_id", "rusher_player_id")
  saveRDS(rbindlist(lapply(PART_SEASONS, function(s) {
    x <- as.data.table(nflreadr::load_pbp(s)); x[, intersect(CREDIT_COLS, names(x)), with = FALSE]
  }), fill = TRUE), credit_file)
}
pc <- readRDS(credit_file)
pc <- merge(d[, .(row, game_id, play_id)], pc, by = c("game_id", "play_id"))
pc[is.na(epa), epa := 0]
mk <- function(col, stat, side, val = 1) {
  team <- if (side == "Defense") pc$defteam else pc$posteam
  ok <- !is.na(pc[[col]])
  out <- data.table(row = pc$row[ok], k = paste(side, pc[[col]][ok], team[ok], sep = "|"), stat = stat,
                    v = if (identical(val, "epa")) pc$epa[ok] else val)
  setnames(out, "k", "key")[]
}
cl <- rbind(mk("sack_player_id", "sacks", "Defense"), mk("half_sack_1_player_id", "sacks", "Defense", 0.5),
            mk("half_sack_2_player_id", "sacks", "Defense", 0.5), mk("qb_hit_1_player_id", "qb_hits", "Defense"),
            mk("qb_hit_2_player_id", "qb_hits", "Defense"), mk("tackle_for_loss_1_player_id", "tfl", "Defense"),
            mk("tackle_for_loss_2_player_id", "tfl", "Defense"), mk("pass_defense_1_player_id", "pd", "Defense"),
            mk("pass_defense_2_player_id", "pd", "Defense"), mk("interception_player_id", "ints", "Defense"),
            mk("forced_fumble_player_1_player_id", "ff", "Defense"),
            mk("receiver_player_id", "targets", "Offense"), mk("receiver_player_id", "rec_epa", "Offense", "epa"),
            mk("rusher_player_id", "carries", "Offense"), mk("rusher_player_id", "rush_epa", "Offense", "epa"))
cl <- cl[key %in% stints$key]
STATS <- c("sacks", "qb_hits", "tfl", "pd", "ints", "ff", "targets", "rec_epa", "carries", "rush_epa")
K <- 500

# Per-snap rates from the given plays only, pulled towards the side x position-group average.
stat_rates <- function(rows) {
  inr <- logical(nrow(d)); inr[rows] <- TRUE
  sn <- long[inr[row], .(snaps = .N), by = key]
  cr <- dcast(cl[inr[row], .(v = sum(v)), by = .(key, stat)], key ~ stat, value.var = "v", fill = 0)
  s <- merge(stints[, .(key, side, group)], sn, by = "key", all.x = TRUE)
  s <- merge(s, cr, by = "key", all.x = TRUE)
  for (st in STATS) { if (!st %in% names(s)) s[, (st) := 0]; set(s, which(is.na(s[[st]])), st, 0) }
  s[is.na(snaps), snaps := 0]
  for (st in STATS) {
    s[, grp := sum(get(st)) / pmax(sum(snaps), 1), by = .(side, group)]
    s[, (st) := (get(st) + K * grp) / (snaps + K)]
  }
  s <- s[match(stints$key, key)]
  m <- as.matrix(s[, ..STATS]); m <- scale(m)          # comparable scales for the lm
  m[is.na(m)] <- 0
  m * ifelse(matrix(rep(stints$side, length(STATS)), ncol = length(STATS)) == "Defense",
             matrix(STATS %in% STATS[1:6], nrow(m), length(STATS), byrow = TRUE),
             matrix(STATS %in% STATS[7:10], nrow(m), length(STATS), byrow = TRUE))
}
prior_mean <- function(beta, rates = NULL) {
  s <- copy(stints)[, b := beta]
  if (is.null(rates)) return(unname(predict(lm(b ~ 0 + side:group + side:log_snaps, s, weights = on_n), s)))
  s <- cbind(s, as.data.table(rates))
  f <- as.formula(paste("b ~ 0 + side:group + side:log_snaps +", paste(STATS, collapse = " + ")))
  unname(predict(lm(f, s, weights = on_n), s))
}

# ---- Cross-validation, same folds as 10 ---------------------------------------------------------------
set.seed(SEED)
games <- unique(d$game_id)
fold <- sample(rep(1:5, length.out = length(games)))[match(d$game_id, games)]
cv <- list()
for (k in 1:5) {
  tr <- which(fold != k); te <- which(fold == k)
  b0 <- beta_at(gfit(tr, c(BASE * 4, BASE)), tr, BASE)
  for (v in c("B. Role pull", "C. Role + stats pull")) {
    m <- prior_mean(b0, if (v == "C. Role + stats pull") stat_rates(tr) else NULL)
    off <- as.numeric(Xp %*% m)
    f <- gfit(tr, PLAYS, off[tr])
    pr <- predict(f, X[te, ], newoffset = off[te])
    cv[[length(cv) + 1]] <- data.table(fold = k, version = v, plays = sort(PLAYS, decreasing = TRUE), mse = apply(pr, 2, mse, y[te]))
  }
  cat("fold", k, "done\n")
}
cvall <- rbindlist(cv)[, .(mse = mean(mse)), by = .(version, plays)]
fwrite(cvall, file.path(OUT, "ridge_stats_cv.csv"))
print(cvall[order(version, plays)])
best <- cvall[, .SD[which.min(mse)], by = version]
print(best)
bestC <- best[version == "C. Role + stats pull", plays]; bestB <- best[version == "B. Role pull", plays]
c_wins <- best[version == "C. Role + stats pull", mse] < best[version == "B. Role pull", mse]
cat("Stats pull predicts held-out games better:", c_wins, "\n")

# ---- Final fits and odd v even repeatability ------------------------------------------------------------
fit_version <- function(rows, plays, stats) {
  b0 <- beta_at(gfit(rows, c(BASE * 4, BASE)), rows, BASE)
  m <- prior_mean(b0, if (stats) stat_rates(rows) else NULL)
  off <- as.numeric(Xp[rows, ] %*% m)
  beta_at(gfit(rows, c(plays * 4, plays), off), rows, plays) + m
}
gi <- unique(d[, .(game_id, season, week)])[order(season, week, game_id)][, parity := seq_len(.N) %% 2]
par <- gi$parity[match(d$game_id, gi$game_id)]
q <- stints$on_n >= MIN_ON & stints$group != "QB"
rel <- rbindlist(lapply(list(list("B. Role pull", bestB, FALSE), list("C. Role + stats pull", bestC, TRUE)), function(v) {
  o <- fit_version(which(par == 1), v[[2]], v[[3]]); e <- fit_version(which(par == 0), v[[2]], v[[3]])
  data.table(version = v[[1]], stints = sum(q), odd_v_even_correlation = cor(o[q], e[q]))
}))
fwrite(rel, file.path(OUT, "ridge_stats_reliability.csv"))
print(rel)

all_rows <- seq_len(nrow(d))
stints[, sign := fifelse(side == "Defense", -1, 1)]
stints[, `:=`(role = sign * fit_version(all_rows, bestB, FALSE), stats = sign * fit_version(all_rows, bestC, TRUE))]

n <- rbind(snaps[nzchar(offense_players), .(pid = unlist(strsplit(offense_players, ";", fixed = TRUE))), by = .(team = posteam, season, game_id, play_id)][, side := "Offense"],
           snaps[nzchar(defense_players), .(pid = unlist(strsplit(defense_players, ";", fixed = TRUE))), by = .(team = defteam, season, game_id, play_id)][, side := "Defense"])
n <- n[, .N, by = .(side, pid, team, season)][, .(snaps_per_season = mean(N), first = min(season), last = max(season)), by = .(side, pid, team)]
lb <- merge(stints[q], n, by = c("side", "pid", "team"), all.x = TRUE)
for (v in c("role", "stats")) {
  lb[, paste0("wins_", v) := (get(v) - mean(get(v))) * snaps_per_season / ppw, by = side]
  lb[, paste0("rank_", v) := frank(-get(paste0("wins_", v)), ties.method = "first")]
}
lb[, seasons_lab := fifelse(first == last, as.character(first), paste0(first, "-", substr(last, 3, 4)))]
setorder(lb, rank_stats)
fwrite(lb[, .(rank_stats, rank_role, side, name, position, group, team, seasons_lab, on_n, snaps_per_season,
              wins_stats, wins_role, pid)], file.path(OUT, "player_leaderboard_ridge_stats.csv"))
who <- c("Prince Amukamara", "Micah Parsons", "Myles Garrett", "Kenny Clark", "CeeDee Lamb", "T.J. Watt",
         "Harrison Smith", "Tyreek Hill", "Chris Jones", "Aaron Donald", "Nick Bosa")
cmp <- lb[name %in% who, .(name, team, seasons_lab, on_n, rank_role, rank_stats, wins_role = round(wins_role, 2), wins_stats = round(wins_stats, 2))][order(rank_stats)]
fwrite(cmp, file.path(OUT, "ridge_stats_vs_role.csv"))
print(cmp)
cat("Rank correlation role v stats:", cor(lb$rank_role, lb$rank_stats), "\n")
cat("Offense in stats top 25:", lb[rank_stats <= 25, sum(side == "Offense")], "\n")
print(lb[rank_stats <= 30, .(rank_stats, rank_role, name, position, team, seasons_lab, on_n, w = round(wins_stats, 2))])

top <- lb[rank_stats <= 25]
top[, lab := sprintf("%d. %s, %s (%s, %s)", rank_stats, name, position, team, seasons_lab)]
top[, lab := factor(lab, rev(lab))]
BG <- "#262626"; TEAL <- "#5BC7D6"; INK <- "#F2F2F2"; MUTED <- "#A8A8A8"
p <- ggplot(top, aes(wins_stats, lab, fill = side)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.2f", wins_stats)), hjust = -0.15, size = 3, colour = INK) +
  scale_fill_manual(values = c(Offense = TEAL, Defense = "#FFFFFF"), breaks = c("Offense", "Defense"), name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Non-quarterback leaderboard: every player in one model, pulled towards what his own stats suggest",
       subtitle = sprintf("Ridge-regression plus-minus, 2016-2025, %d stints with 1,500+ snaps. %d of the top 25 play offense.\nThe top few are too close to separate.", nrow(lb), top[side == "Offense", .N]),
       x = "Wins per season over a typical starter", y = NULL,
       caption = sprintf("Pull towards a typical player of the same position, playing time and credited stats per snap; strength %s plays, set on held-out games.\nWins = EPA per play better than a typical starter x snaps per season / %.0f points per win.", format(bestC, big.mark = ","), ppw)) +
  theme_proj() +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#3A3A3A", linewidth = 0.3),
        plot.title.position = "plot", plot.background = element_rect(fill = BG, colour = NA),
        panel.background = element_rect(fill = BG, colour = NA), legend.background = element_rect(fill = BG, colour = NA),
        legend.key = element_rect(fill = BG, colour = NA), legend.text = element_text(colour = INK),
        plot.title = element_text(colour = INK), plot.subtitle = element_text(colour = MUTED),
        plot.caption = element_text(colour = MUTED), axis.text = element_text(colour = INK),
        axis.title = element_text(colour = MUTED))
ggsave(file.path(OUT, "player_leaderboard_ridge_stats.png"), p, width = 11, height = 7.5, dpi = 150)

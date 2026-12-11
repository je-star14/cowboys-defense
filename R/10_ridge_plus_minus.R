# Ridge-regression plus-minus (RAPM): every player on the field in one model, offense and defense.
#
# Why: on/off (07, corrected in 09) compares a player with whoever replaced him, so a star with a poor
# backup looks better than one with a good backup. Here each play's EPA is explained by all 22 players
# at once (plus the situation), so a backup has his own number, estimated from every snap he played,
# and the starter is no longer measured against him.
#
# Two versions:
#   A. Plain ridge: every player is pulled towards the league-average player (0).
#   B. Ridge with a role prior: every player is pulled towards what is typical for his position group
#      and playing time instead. A rarely used backup is pulled towards "typical rarely used backup",
#      which is usually below average, so the starter is not handed credit the backup's bad snaps earned.
#      The prior is fitted on training games only inside the cross-validation, so it is checked fairly.
# How hard to pull (the ridge strength) is chosen by 5-fold cross-validation with whole games held out.
# One strength is shared by offense and defense (the lesson from 09).
#
# Outputs: ridge_cv.csv, ridge_reliability.csv, player_leaderboard_ridge.csv, ridge_vs_onoff.csv,
#          ridge_all_stints.csv, onoff_gap_split_ridge.csv,
#          backups_ridge.csv, player_leaderboard_ridge.png

source(file.path("R", "analysis_helpers.R"))
source(file.path("R", "models.R"))
suppressPackageStartupMessages({ library(Matrix); library(glmnet) })

snaps <- readRDS(file.path(PROC, "def_plays.rds"))
players <- readRDS(file.path("data", "raw", "players.rds"))
ppw <- fread(file.path(OUT, "conversion_rates.csv"))$points_per_win
onoff <- fread(file.path(OUT, "player_leaderboard_corrected.csv"))
PARSONS <- "00-0036932"

d <- snaps[competitive(wp) & !is.na(epa) & nzchar(offense_players) & nzchar(defense_players)]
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

# Ridge strength in "plays": a player needs about this many snaps before his data outweighs the pull.
PLAYS <- c(500, 1000, 2000, 3000, 5000, 7500, 10000, 15000, 20000, 30000, 50000, 100000)
fit_path <- function(rows, offset = NULL) {
  glmnet(X[rows, ], y[rows], alpha = 0, penalty.factor = pf, standardize = FALSE,
         lambda = sort(PLAYS / length(rows), decreasing = TRUE), offset = offset, control = list(thresh = 1e-9, maxit = 1e6))
}
# Role prior: player effects (signed so positive = better) on side x position group + side x log snaps,
# weighted by snaps. Returns the prior mean of each stint's raw coefficient.
role_prior <- function(beta, w) {
  s <- copy(stints)[, b := beta]
  pm <- lm(b ~ 0 + side:group + side:log_snaps, s, weights = w)
  unname(predict(pm, s))
}
mse <- function(a, b) mean((a - b)^2)

# ---- Cross-validation: whole games held out ------------------------------------------------------
set.seed(2026)
games <- unique(d$game_id)
fold <- sample(rep(1:5, length.out = length(games)))[match(d$game_id, games)]
lam_order <- sort(PLAYS, decreasing = TRUE)
cv <- list(); base_fits <- list()
for (k in 1:5) {
  tr <- which(fold != k); te <- which(fold == k)
  f <- fit_path(tr); base_fits[[k]] <- f
  pred <- predict(f, X[te, ])
  sit <- lm.fit(cbind(1, as.matrix(Xs[tr, ])), y[tr])$coefficients; sit[is.na(sit)] <- 0
  cv[[length(cv) + 1]] <- data.table(fold = k, version = "A. Plain ridge", plays = lam_order,
                                     mse = apply(pred, 2, mse, y[te]),
                                     mse_situation_only = mse(cbind(1, as.matrix(Xs[te, ])) %*% sit, y[te]))
  cat("fold", k, "plain done\n")
}
cvA <- rbindlist(cv)[, .(mse = mean(mse), mse_situation_only = mean(mse_situation_only)), by = .(version, plays)]
bestA <- cvA[which.min(mse), plays]
cat("Best plain strength (plays):", bestA, "\n")

for (k in 1:5) {
  tr <- which(fold != k); te <- which(fold == k)
  f <- base_fits[[k]]
  beta <- as.numeric(coef(f, s = bestA / length(tr)))[-1][pcols]
  m <- role_prior(beta, stints$on_n)            # prior from training games only
  off_all <- as.numeric(Xp %*% m)
  f2 <- fit_path(tr, offset = off_all[tr])
  pred <- predict(f2, X[te, ], newoffset = off_all[te])
  cv[[length(cv) + 1]] <- data.table(fold = k, version = "B. Ridge with role prior", plays = lam_order,
                                     mse = apply(pred, 2, mse, y[te]), mse_situation_only = NA_real_)
  cat("fold", k, "prior done\n")
}
cvall <- rbindlist(cv)[, .(mse = mean(mse), mse_situation_only = mean(mse_situation_only)), by = .(version, plays)]
base_mse <- cvA$mse_situation_only[1]
cvall[, gain_vs_situation_only := base_mse - mse]
fwrite(cvall, file.path(OUT, "ridge_cv.csv"))
print(cvall)
bestB <- cvall[version == "B. Ridge with role prior"][which.min(mse), plays]
use_prior <- cvall[version == "B. Ridge with role prior", min(mse)] < cvall[version == "A. Plain ridge", min(mse)]
cat("Best prior strength:", bestB, " role prior wins on held-out games:", use_prior, "\n")

# ---- Final fits on every game ------------------------------------------------------------------
all_rows <- seq_len(nrow(d))
fit_once <- function(rows, plays, prior) {
  f <- glmnet(X[rows, ], y[rows], alpha = 0, penalty.factor = pf, standardize = FALSE,
              lambda = c(plays * 4, plays) / length(rows), control = list(thresh = 1e-9, maxit = 1e6))
  beta <- as.numeric(coef(f, s = plays / length(rows)))[-1][pcols]
  if (!prior) return(list(beta = beta, m = rep(0, length(beta))))
  b0 <- as.numeric(coef(glmnet(X[rows, ], y[rows], alpha = 0, penalty.factor = pf, standardize = FALSE,
                               lambda = c(bestA * 4, bestA) / length(rows), control = list(thresh = 1e-9, maxit = 1e6)),
                        s = bestA / length(rows)))[-1][pcols]
  m <- role_prior(b0, stints$on_n)
  off <- as.numeric(Xp[rows, ] %*% m)
  f2 <- glmnet(X[rows, ], y[rows], alpha = 0, penalty.factor = pf, standardize = FALSE, offset = off,
               lambda = c(plays * 4, plays) / length(rows), control = list(thresh = 1e-9, maxit = 1e6))
  list(beta = as.numeric(coef(f2, s = plays / length(rows)))[-1][pcols] + m, m = m)
}
A <- fit_once(all_rows, bestA, FALSE)
B <- fit_once(all_rows, bestB, TRUE)
stints[, `:=`(sign = fifelse(side == "Defense", -1, 1))]
stints[, `:=`(plain = sign * A$beta, role = sign * B$beta, prior_mean = sign * B$m)]

# ---- Does it repeat? Fit on odd games, then on even games, and compare the same players -------------
gi <-unique(d[, .(game_id, season, week)])[order(season, week, game_id)][, parity := seq_len(.N) %% 2]
par <- gi$parity[match(d$game_id, gi$game_id)]
rel <- rbindlist(lapply(list(list("A. Plain ridge", bestA, FALSE), list("B. Ridge with role prior", bestB, TRUE)), function(v) {
  o <- fit_once(which(par == 1), v[[2]], v[[3]])$beta; e <- fit_once(which(par == 0), v[[2]], v[[3]])$beta
  q <- stints$on_n >= 1500 & stints$group != "QB"
  data.table(version = v[[1]], stints = sum(q), odd_v_even_correlation = cor(o[q], e[q]))
}))
fwrite(rel, file.path(OUT, "ridge_reliability.csv"))
print(rel)

# ---- Leaderboard in the same units as 07/09 ------------------------------------------------------
n <- rbind(snaps[nzchar(offense_players), .(pid = unlist(strsplit(offense_players, ";", fixed = TRUE))), by = .(team = posteam, season, game_id, play_id)][, side := "Offense"],
           snaps[nzchar(defense_players), .(pid = unlist(strsplit(defense_players, ";", fixed = TRUE))), by = .(team = defteam, season, game_id, play_id)][, side := "Defense"])
n <- n[, .N, by = .(side, pid, team, season)][, .(snaps_per_season = mean(N), first = min(season), last = max(season)), by = .(side, pid, team)]
stints <- merge(stints, n, by = c("side", "pid", "team"), all.x = TRUE)
est <- if (use_prior) "role" else "plain"
lb <- stints[on_n >= 1500 & group != "QB"]
# Typical starter = the average qualifying stint on that side, as in 07/09.
lb[, epa_better := get(est) - mean(get(est)), by = side]
lb[, wins_per_season := epa_better * snaps_per_season / ppw]
setorder(lb, -wins_per_season)
lb[, rank := .I]; lb[, rank_side := seq_len(.N), by = side]
lb[, seasons_lab := fifelse(first == last, as.character(first), paste0(first, "-", substr(last, 3, 4)))]
lb[onoff, on = c("pid", "team"), onoff_rank := i.rank]
lb[, onoff_qualifies := !is.na(onoff_rank)]
fwrite(lb[, .(rank, onoff_rank, rank_side, side, name, position, group, team, seasons_lab, games, on_n,
              snaps_per_season, plain, role, prior_mean, epa_better, wins_per_season, pid)],
       file.path(OUT, "player_leaderboard_ridge.csv"))
cat("Estimate used:", est, "\n")
print(head(lb[, .(rank, onoff_rank, side, name, position, team, seasons_lab, on_n, wins = round(wins_per_season, 2))], 30))

# Same players, both methods: how close are they?
both <- lb[onoff_qualifies == TRUE]
both[, ridge_rank_common := frank(-wins_per_season)]
both[onoff, on = c("pid", "team"), onoff_wins := i.wins_per_season]
both[, onoff_rank_common := frank(-onoff_wins)]
who <- c("Micah Parsons", "Kenny Clark", "Myles Garrett", "Chris Jones", "T.J. Watt", "Nick Bosa",
         "Aaron Donald", "CeeDee Lamb", "DeMarcus Lawrence", "Trey Hendrickson")
cmp <- rbind(
  data.table(check = "Spearman correlation of the two rankings (same players)",
             value = both[, cor(ridge_rank_common, onoff_rank_common)]),
  data.table(check = "Offense players in ridge top 25", value = lb[rank <= 25, sum(side == "Offense")]),
  data.table(check = "Stints in ridge leaderboard (1,500+ snaps, no QBs)", value = nrow(lb)),
  data.table(check = "...of which on/off could not rate (too few off snaps)", value = lb[onoff_qualifies == FALSE, .N]))
fwrite(cmp, file.path(OUT, "ridge_vs_onoff.csv"))
print(cmp)
print(lb[name %in% who, .(name, team, seasons_lab, ridge_rank = rank, onoff_rank, wins = round(wins_per_season, 2))][order(ridge_rank)])

# ---- Every stint's rating (backups included) --------------------------------------------------------
fwrite(stints[, .(side, name, position, group, team, pid, on_n, plain, role, prior_mean)], file.path(OUT, "ridge_all_stints.csv"))

# ---- Why on/off and ridge disagree: split a player's on/off gap into who caused it -------------------
# In his team's games, the on/off gap in EPA allowed is the gap between plays with him and plays without.
# The ridge model says what each player on the field is worth, so the gap splits into: the player himself,
# the backups who were on more when he was off, the other defenders, the opposing offense, and the rest
# (situation and luck). Signed so positive = better for his defense. Per play.
decompose <- function(who, tm, seasons) {
  g <- d[defteam == tm & season %in% seasons]
  g <- g[game_id %in% g[grepl(who, defense_players, fixed = TRUE), unique(game_id)]]
  inn <- grepl(who, g$defense_players, fixed = TRUE)
  share <- function(x) {
    l <- rbind(x[, .(key = paste("Defense", unlist(strsplit(defense_players, ";", fixed = TRUE)), defteam, sep = "|")), by = play_id],
               x[, .(key = paste("Offense", unlist(strsplit(offense_players, ";", fixed = TRUE)), posteam, sep = "|")), by = play_id])
    l[, .(s = .N / nrow(x)), by = key]
  }
  sh <- merge(share(g[inn])[, .(key, s_on = s)], share(g[!inn])[, .(key, s_off = s)], by = "key", all = TRUE)
  sh[is.na(s_on), s_on := 0][is.na(s_off), s_off := 0]
  sh <- merge(sh, stints[, .(key, side, pid, name, raw = sign * role)], by = "key")
  sh[, part := -(s_on - s_off) * raw]           # better-for-defense contribution
  me <- paste("Defense", who, tm, sep = "|")
  sh[, who_is := fcase(key == me, "Himself", side == "Offense", "Opposing offense",
                       s_on - s_off < 0, "His backups", default = "Other defenders")]
  gap <- -(mean(g$epa[inn]) - mean(g$epa[!inn]))
  out <- sh[, .(per_play = sum(part)), by = who_is]
  out <- rbind(out, data.table(who_is = "Situation and luck", per_play = gap - sum(out$per_play)))
  out[, `:=`(player = stints[key == me, name], on_off_gap = gap, snaps_on = sum(inn), snaps_off = sum(!inn))]
  bk <- sh[who_is == "His backups"][order(s_on - s_off)][1:6, .(player = stints[key == me, name], backup = name,
            extra_share_when_off = s_off - s_on, backup_rating = sign(1) * -raw, part)]
  list(out = out, backups = bk)
}
dec <- list(decompose(PARSONS, "DAL", PARSONS_DAL), decompose("00-0033120", "GB", 2016:2024))
fwrite(rbindlist(lapply(dec, `[[`, "out")), file.path(OUT, "onoff_gap_split_ridge.csv"))
fwrite(rbindlist(lapply(dec, `[[`, "backups")), file.path(OUT, "backups_ridge.csv"))
print(rbindlist(lapply(dec, `[[`, "out")))
print(rbindlist(lapply(dec, `[[`, "backups")))

# ---- Chart ------------------------------------------------------------------------------------------
top <- lb[rank <= 25]
top[, lab := sprintf("%d. %s, %s (%s, %s)", rank, name, position, team, seasons_lab)]
top[, lab := factor(lab, rev(lab))]
BG <- "#262626"; TEAL <- "#5BC7D6"; INK <- "#F2F2F2"; MUTED <- "#A8A8A8"
p <- ggplot(top, aes(wins_per_season, lab, fill = side)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.2f", wins_per_season)), hjust = -0.15, size = 3, colour = INK) +
  scale_fill_manual(values = c(Offense = TEAL, Defense = "#FFFFFF"), breaks = c("Offense", "Defense"), name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Non-quarterback leaderboard, every player in one model: wins a season over a typical starter",
       subtitle = sprintf("Ridge-regression plus-minus, 2016-2025: each play's EPA explained by all 22 players at once, so nobody is measured\nagainst his own backup. %d stints with 1,500+ snaps. %d of the top 25 play offense. The top few are too close to separate.",
                          nrow(lb), top[side == "Offense", .N]),
       x = "Wins per season over a typical starter", y = NULL,
       caption = sprintf("Pull towards %s set by cross-validation on held-out games (%s plays).\nWins = EPA per play better than a typical starter x snaps per season / %.0f points per win.",
                         if (use_prior) "a typical player of the same position and playing time" else "the average player",
                         format(if (use_prior) bestB else bestA, big.mark = ","), ppw)) +
  theme_proj() +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#3A3A3A", linewidth = 0.3),
        plot.title.position = "plot", plot.background = element_rect(fill = BG, colour = NA),
        panel.background = element_rect(fill = BG, colour = NA), legend.background = element_rect(fill = BG, colour = NA),
        legend.key = element_rect(fill = BG, colour = NA), legend.text = element_text(colour = INK),
        plot.title = element_text(colour = INK), plot.subtitle = element_text(colour = MUTED),
        plot.caption = element_text(colour = MUTED), axis.text = element_text(colour = INK),
        axis.title = element_text(colour = MUTED))
ggsave(file.path(OUT, "player_leaderboard_ridge.png"), p, width = 11, height = 7.5, dpi = 150)

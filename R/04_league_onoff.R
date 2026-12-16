# Every defender's on/off gap, measured the same way as Parsons, 2016-2025.
# Why: off-field snaps are never random (rotation late in long drives, tired defenses), so even
# an average starter shows an on/off gap. Comparing Parsons with the league's starters cancels
# the bias they all share, and the split-half calibration says how much of each gap is noise.
# Method: EPA residual after situation (down, distance, field, score, clock, WP, snap in drive),
# demeaned within each team-game, competitive snaps only (offense WP 5-95%). Each player's gap is
# on minus off within the games he played. Gaps are adjusted for sample size (empirical Bayes,
# prior = the average starter's gap, noise scale from odd v even games).
# Outputs: league_onoff_stints.csv, league_onoff_seasons.csv, onoff_calibration.csv,
#          parsons_adjusted.csv

source(file.path("R", "analysis_helpers.R"))
source(file.path("R", "models.R"))
PARSONS <- "00-0036932"

dp <- readRDS(file.path(PROC, "def_plays.rds"))[competitive(wp)]
res_fit <- lm(as.formula(paste("epa ~", SITUATION)), dp)
dp[, r := epa - predict(res_fit, dp)]
dp[, r := r - mean(r), by = .(game_id, defteam)]
s_r <- sd(dp$r)
dp[, row := .I]
tot <- dp[, .(tot_n = .N, tot_sum = sum(r)), by = .(game_id, defteam, season, week)]
setorder(tot, defteam, season, week)

long <- dp[, .(pid = unlist(strsplit(defense_players, ";", fixed = TRUE))), by = row]
long <- merge(long, dp[, .(row, game_id, defteam, r)], by = "row")
pg <- long[, .(on_n = .N, on_sum = sum(r)), by = .(pid, game_id, defteam)]
pg <- merge(pg, tot, by = c("game_id", "defteam"))
setorder(pg, pid, defteam, season, week)
pg[, half := c("a", "b")[(seq_len(.N) - 1) %% 2 + 1], by = .(pid, defteam)]   # odd v even games

players <- readRDS(file.path("data", "raw", "players.rds"))
FRONT <- c("DE", "DT", "DL", "NT", "LB", "OLB", "ILB", "MLB")

summarise_pool <- function(by, min_on, min_off) {
  agg <- function(x, keys) x[, .(on_n = sum(on_n), on_sum = sum(on_sum), tot_n = sum(tot_n),
                                 tot_sum = sum(tot_sum), games = .N), by = keys]
  full <- agg(pg, by)
  full[, `:=`(off_n = tot_n - on_n, gap = onoff_from_sums(on_sum, on_n, tot_sum, tot_n))]
  full <- full[on_n >= min_on & off_n >= min_off]
  halves <- agg(pg, c(by, "half"))[, gap := onoff_from_sums(on_sum, on_n, tot_sum, tot_n)]
  halves[, base := s_r^2 * (1 / on_n + 1 / (tot_n - on_n))]
  hw <- dcast(halves, as.formula(paste(paste(by, collapse = "+"), "~ half")), value.var = c("gap", "base"))
  full <- merge(full, hw, by = by, all.x = TRUE)
  cal <- split_half_calibration(full$gap_a, full$gap_b, full$base_a, full$base_b)
  mu <- mean(full$gap)
  full[, v := cal$k * s_r^2 * (1 / on_n + 1 / off_n)]
  full[, adjusted := eb_shrink(gap, v, mu, cal$tau2)]
  full[, `:=`(vs_typical = adjusted - mu, raw_vs_typical = gap - mu)]
  full <- merge(full, players[, .(pid = gsis_id, name = display_name, position)], by = "pid", all.x = TRUE)
  full[, front7 := position %in% FRONT]
  full[, rank_all := frank(adjusted, ties.method = "min")]        # most negative = best
  if (cal$tau2 == 0) full[, rank_all := NA_integer_]             # all pulled to the mean: no ranking
  full[front7 == TRUE & cal$tau2 > 0, rank_front7 := frank(adjusted, ties.method = "min")]
  list(table = full[order(adjusted)],
       cal = data.table(pool = paste(by, collapse = "+"), min_on, min_off, players = nrow(full),
                        typical_gap = mu, true_sd = sqrt(cal$tau2), noise_scale_k = cal$k,
                        half_reliability = cal$reliability_half))
}

# Pool 1: player-team stints (all seasons with that team), regular starters with real rotation.
pg_stint <- copy(pg)
st <- summarise_pool(c("pid", "defteam"), min_on = 1500, min_off = 200)
# Pool 2: single player-team-seasons (for Parsons' seasons and Green Bay 2025).
pg <- merge(pg, tot[, .(game_id, defteam)], by = c("game_id", "defteam"))
ss <- summarise_pool(c("pid", "defteam", "season"), min_on = 400, min_off = 80)

fwrite(st$table, file.path(OUT, "league_onoff_stints.csv"))
fwrite(ss$table, file.path(OUT, "league_onoff_seasons.csv"))
cal <- rbind(st$cal, ss$cal)
fwrite(cal, file.path(OUT, "onoff_calibration.csv"))
print(cal)

par_st <- st$table[pid == PARSONS][, level := "Stint"]
par_ss <- ss$table[pid == PARSONS][, level := "Season"]
n_st <- nrow(st$table); n_st7 <- st$table[front7 == TRUE, .N]
n_ss <- ss$table[, .N, by = season]; n_ss7 <- ss$table[front7 == TRUE, .N, by = season]
par <- rbind(par_st, par_ss, fill = TRUE)
par[, pool_size := fifelse(level == "Stint", n_st, n_ss$N[match(season, n_ss$season)])]
par[, pool_front7 := fifelse(level == "Stint", n_st7, n_ss7$N[match(season, n_ss7$season)])]
fwrite(par, file.path(OUT, "parsons_adjusted.csv"))
print(par[, .(level, defteam, season, on_n, off_n, gap = round(gap, 3), adjusted = round(adjusted, 3),
              vs_typical = round(vs_typical, 3), raw_vs_typical = round(raw_vs_typical, 3),
              rank_all, pool_size, rank_front7, pool_front7)])
cat("\nBest adjusted stints:\n")
print(head(st$table[, .(name, position, defteam, on_n, off_n, gap = round(gap, 3), adjusted = round(adjusted, 3))], 15))

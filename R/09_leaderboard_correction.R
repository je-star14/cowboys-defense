# Correction to the non-QB leaderboard in 07_player_leaderboard.R, which is kept as first published.
#
# What went wrong: every player's on/off gap is pulled towards the average because small samples are
# noisy. 07 estimated the strength of that pull separately for offense and defense. Offense came out
# with about a quarter of the defense's true-effect variance, so offensive players were pulled in much
# harder and all 25 of the top 25 were defenders.
# Why that was not justified: the raw gaps are equally spread on both sides, and the odd v even game
# correlations behind the two strengths (0.06 and 0.01) cannot be told apart.
# The fix: one true-effect variance shared by both sides. Noise and the typical starter stay per side.
# Quarterbacks are also removed before anything is estimated, not after.
# Then the new ranking is re-run under other cutoffs and strengths to see what holds.
#
# Outputs: player_leaderboard_corrected.csv and .png, leaderboard_correction_check.csv (the evidence),
#          leaderboard_sensitivity.csv (the re-runs)

source(file.path("R", "analysis_helpers.R"))
source(file.path("R", "models.R"))

snaps <- readRDS(file.path(PROC, "def_plays.rds"))
players <- readRDS(file.path("data", "raw", "players.rds"))
ppw <- fread(file.path(OUT, "conversion_rates.csv"))$points_per_win
original <- fread(file.path(OUT, "player_leaderboard.csv"))
comp <- snaps[competitive(wp)]

# ---- Same on/off gaps as 07, for the loosest cutoffs tried (tighter ones are subsets) ---------
sides <- list(list(side = "Defense", team = "defteam", col = "defense_players", sign = -1),
              list(side = "Offense", team = "posteam", col = "offense_players", sign = 1))
gaps <- rbindlist(lapply(sides, function(s) {
  has <- function(x) x[!is.na(get(s$col)) & get(s$col) != ""]
  lo <- league_onoff(has(comp), s$team, s$col, min_on = 1000, min_off = 100)
  # Noise variance before the per-pool scale k, which rank_players() re-estimates.
  t <- lo$table[, naive_v := v / lo$cal$noise_scale_k]
  n <- has(snaps)[, .(pid = unlist(strsplit(get(s$col), ";", fixed = TRUE))),
                  by = .(team = get(s$team), season, game_id, play_id)]
  n <- n[, .N, by = .(pid, team, season)][, .(snaps_per_season = mean(N)), by = .(pid, team)]
  t <- merge(t, n, by = c("pid", "team"))
  t <- merge(t, players[, .(pid = gsis_id, name = display_name, position)], by = "pid", all.x = TRUE)
  t[is.na(position) | position != "QB"][, `:=`(side = s$side, sign = s$sign)]
}), fill = TRUE)

# shared = FALSE is the original method. strength multiplies the true-effect variance.
rank_players <- function(min_on = 1500, min_off = 200, strength = 1, shared = TRUE) {
  d <- gaps[on_n >= min_on & off_n >= min_off]
  cal <- d[, {
    ok <- is.finite(gap_a) & is.finite(gap_b)
    .(stints = .N, players = uniqueN(pid), typical_gap = mean(gap), raw_sd = sd(gap),
      half_reliability = cor(gap_a[ok], gap_b[ok]), cov_ab = cov(gap_a[ok], gap_b[ok]),
      k = split_half_calibration(gap_a, gap_b, base_a, base_b)$k)
  }, by = side]
  cal[, tau2 := strength * (if (shared) pooled_tau2(cov_ab, stints) else pmax(cov_ab, 0))]
  d <- merge(d, cal[, .(side, typical_gap, k, tau2)], by = "side")
  # Positive = better for his team on both sides (defense gaps are EPA allowed, so flipped).
  d[, `:=`(raw_epa_better = sign * (gap - typical_gap),
           epa_better = sign * (eb_shrink(gap, k * naive_v, typical_gap, tau2) - typical_gap))]
  d[, points_per_season := epa_better * snaps_per_season]
  d[, wins_per_season := points_per_season / ppw]
  setorder(d, -wins_per_season)
  d[, rank := .I]
  d[, rank_side := seq_len(.N), by = side]
  list(table = d, cal = cal)
}

# ---- The evidence: is there a reason to treat the sides differently? ---------------------------
old <- rank_players(shared = FALSE); new <- rank_players()
check <- new$cal[, .(side, stints, players, raw_sd, half_reliability)]
check[, p_same_reliability := cor_diff_p(half_reliability[1], stints[1], half_reliability[2], stints[2])]
for (v in c("old", "new")) {
  x <- get(v)$table[, .(sd = sd(epa_better), top25 = sum(rank <= 25)), by = side]
  check[x, on = "side", paste0(c("adjusted_sd_", "in_top25_"), v) := .(i.sd, i.top25)]
}
fwrite(check, file.path(OUT, "leaderboard_correction_check.csv"))
print(check)

# ---- Corrected leaderboard -------------------------------------------------------------------
lb <- new$table
lb[, seasons_lab := fifelse(first == last, as.character(first), paste0(first, "-", substr(last, 3, 4)))]
lb[original, on = c("pid", "team"), original_rank := i.rank]
fwrite(lb[, .(rank, original_rank, rank_side, side, name, position, team, seasons_lab, games, on_n, off_n,
              snaps_per_season, raw_epa_better, epa_better, points_per_season, wins_per_season, pid)],
       file.path(OUT, "player_leaderboard_corrected.csv"))

top <- lb[rank <= 25]
top[, lab := sprintf("%d. %s, %s (%s, %s)", rank, name, position, team, seasons_lab)]
top[, lab := factor(lab, rev(lab))]
BG <- "#262626"; TEAL <- "#5BC7D6"; INK <- "#F2F2F2"; MUTED <- "#A8A8A8"
p <- ggplot(top, aes(wins_per_season, lab, fill = side)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.2f", wins_per_season)), hjust = -0.15, size = 3, colour = INK) +
  scale_fill_manual(values = c(Offense = TEAL, Defense = "#FFFFFF"), breaks = c("Offense", "Defense"), name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Non-quarterback leaderboard: wins a season added over a typical starter",
       subtitle = sprintf("Same-game on/off, 2016-2025, with the same sample-size adjustment for both sides. %d offense and %d defense stints\nqualify (1,500+ snaps on, 200+ off). %d of the top 25 play offense. The top few are too close to separate.",
                          lb[side == "Offense", .N], lb[side == "Defense", .N], top[side == "Offense", .N]),
       x = "Wins per season over a typical starter", y = NULL,
       caption = "Wins = EPA per play better than a typical starter x snaps per season / 35 points per win. On/off compares a player with his backups, so\nplayers who rarely come off (most offensive linemen) cannot qualify.") +
  theme_proj() +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#3A3A3A", linewidth = 0.3),
        plot.title.position = "plot", plot.background = element_rect(fill = BG, colour = NA),
        panel.background = element_rect(fill = BG, colour = NA), legend.background = element_rect(fill = BG, colour = NA),
        legend.key = element_rect(fill = BG, colour = NA), legend.text = element_text(colour = INK),
        plot.title = element_text(colour = INK), plot.subtitle = element_text(colour = MUTED),
        plot.caption = element_text(colour = MUTED), axis.text = element_text(colour = INK),
        axis.title = element_text(colour = MUTED))
ggsave(file.path(OUT, "player_leaderboard_corrected.png"), p, width = 10.5, height = 7.5, dpi = 150)

# ---- What holds under other choices? ---------------------------------------------------------
summarise_run <- function(label, ...) {
  d <- rank_players(...)$table
  where <- function(nm, tm) d[name == nm & team == tm, rank]
  data.table(check = label, stints = nrow(d), offense_in_top25 = d[rank <= 25, sum(side == "Offense")],
             lamb = where("CeeDee Lamb", "DAL"), clark = where("Kenny Clark", "GB"),
             parsons = where("Micah Parsons", "DAL"), first = d$name[1], top_wins = d$wins_per_season[1])
}
sens <- rbind(
  summarise_run("Corrected: 1,500 on, 200 off, shared"),
  summarise_run("1,000 on, 200 off", 1000, 200),
  summarise_run("2,000 on, 200 off", 2000, 200),
  summarise_run("1,500 on, 100 off", 1500, 100),
  summarise_run("1,500 on, 400 off", 1500, 400),
  summarise_run("Half the true-effect variance", strength = 0.5),
  summarise_run("Double the true-effect variance", strength = 2),
  summarise_run("Old method: separate by side", shared = FALSE))
fwrite(sens, file.path(OUT, "leaderboard_sensitivity.csv"))
print(sens)

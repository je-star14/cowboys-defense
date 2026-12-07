# Leaderboard: non-quarterback players, offence and defence, by wins added per season over a
# typical starter, from same-game on/off adjusted for sample size. Player-team stints 2016-2025.
# Wins per season = EPA per play better than a typical starter x snaps per season / points per win.
# Outputs: player_leaderboard.csv (every qualifying stint), leaderboard_calibration.csv

source(file.path("R", "analysis_helpers.R"))
source(file.path("R", "models.R"))

snaps <- readRDS(file.path(PROC, "def_plays.rds"))
players <- readRDS(file.path("data", "raw", "players.rds"))
ppw <- fread(file.path(OUT, "conversion_rates.csv"))$points_per_win
comp <- snaps[competitive(wp)]

# All snaps (not only competitive) per player-team-season, to turn per-play value into a season.
count_all <- function(col, team_col) {
  l <- snaps[!is.na(get(col)) & get(col) != "",
             .(pid = unlist(strsplit(get(col), ";", fixed = TRUE))), by = .(team = get(team_col), season, game_id, play_id)]
  l[, .(all_snaps = .N), by = .(pid, team, season)][, .(snaps_per_season = mean(all_snaps)), by = .(pid, team)]
}

sides <- list(
  list(side = "Defence", team = "defteam", col = "defense_players", sign = -1),
  list(side = "Offence", team = "posteam", col = "offense_players", sign = 1))
res <- list(); cals <- list()
for (s in sides) {
  d <- comp[!is.na(get(s$col)) & get(s$col) != ""]
  lo <- league_onoff(d, s$team, s$col)
  t <- merge(lo$table, count_all(s$col, s$team), by = c("pid", "team"), all.x = TRUE)
  # Positive = better for his team on both sides (defence gaps are EPA allowed, so flipped).
  t[, `:=`(side = s$side, epa_better = s$sign * vs_typical, raw_epa_better = s$sign * (gap - lo$cal$typical_gap))]
  res[[s$side]] <- t
  cals[[s$side]] <- lo$cal[, side := s$side]
}
lb <- rbindlist(res, fill = TRUE)
lb <- merge(lb, players[, .(pid = gsis_id, name = display_name, position)], by = "pid", all.x = TRUE)
lb <- lb[is.na(position) | position != "QB"]
lb[, points_per_season := epa_better * snaps_per_season]
lb[, wins_per_season := points_per_season / ppw]
lb[, seasons_lab := fifelse(first == last, as.character(first), paste0(first, "-", substr(last, 3, 4)))]
setorder(lb, -wins_per_season)
lb[, rank := .I]
lb[, rank_side := seq_len(.N), by = side]
fwrite(lb[, .(rank, rank_side, side, name, position, team, seasons_lab, games, on_n, off_n,
              snaps_per_season, raw_epa_better, epa_better, points_per_season, wins_per_season, pid)],
       file.path(OUT, "player_leaderboard.csv"))
cal <- rbindlist(cals); fwrite(cal, file.path(OUT, "leaderboard_calibration.csv"))
print(cal)
print(head(lb[, .(rank, side, name, position, team, seasons_lab, on_n, off_n,
                  epa_better = round(epa_better, 3), wins = round(wins_per_season, 2))], 30))
cat("Stints:", nrow(lb), "\n")
print(lb[pid == "00-0036932", .(rank, rank_side, team, wins_per_season)])

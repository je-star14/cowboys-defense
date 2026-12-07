# Build the play and team-game tables.
# Outputs (data/processed/): plays.rds (scrimmage plays with context), team_games.rds.

source(file.path("R", "analysis_helpers.R"))
pbp <- readRDS(file.path("data", "raw", "pbp_2016_2026.rds"))
pbp[, kind := classify_play(play_type, special_teams_play, qb_kneel, qb_spike, two_point_attempt)]

tg <- team_game_table(pbp)
# Opponent offence quality for each game, leaving that game out: the opponent's season
# offensive EPA per play in its other games (regular season).
tg[, off_epa_pp_loo := loo_mean(off_epa, off_plays, paste(team, season, season_type))]
opp_q <- tg[, .(game_id, opp = team, opp_off_quality = off_epa_pp_loo)]
tg <- merge(tg, opp_q, by = c("game_id", "opp"), all.x = TRUE)
setorder(tg, season, week, team)
saveRDS(tg, file.path(PROC, "team_games.rds"))
cat("team-games:", nrow(tg), " missing EPA:", tg[is.na(off_epa), .N], "\n")
print(tg[season_type == "REG", .(teams = uniqueN(team), games = .N / 2, max_week = max(week)), by = season])

plays <- pbp[kind == "offence" & !is.na(epa) & !is.na(down)]
plays <- merge(plays, opp_q[, .(game_id, posteam = opp, off_quality = opp_off_quality)],
               by = c("game_id", "posteam"), all.x = TRUE)
saveRDS(plays, file.path(PROC, "plays.rds"))
cat("scrimmage plays:", nrow(plays), "\n")

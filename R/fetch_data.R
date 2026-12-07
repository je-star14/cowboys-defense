# Fetch nflverse data for the Cowboys defence project.
# Outputs (data/raw/): pbp_2016_2026.rds (play-by-play, needed columns only),
# participation_2016_2025.rds (players on the field per play), players.rds (ids and names).
# load_participation() has no 2026 file yet, so on/off splits stop at 2025.

suppressPackageStartupMessages({
  library(nflreadr)
  library(data.table)
})
source(file.path("R", "features.R"))

raw_dir <- file.path("data", "raw")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

pbp <- rbindlist(lapply(2016:2026, function(s) {
  d <- as.data.table(load_pbp(s))
  miss <- setdiff(PBP_COLS, names(d))
  if (length(miss)) cat(s, "missing columns:", paste(miss, collapse = ", "), "\n")
  cat(s, nrow(d), "plays\n")
  d[, intersect(PBP_COLS, names(d)), with = FALSE]
}), fill = TRUE)
saveRDS(pbp, file.path(raw_dir, "pbp_2016_2026.rds"))
cat("Saved", nrow(pbp), "plays\n")
print(pbp[season_type == "REG", .(games = uniqueN(game_id), max_week = max(week)), by = season])

part <- rbindlist(lapply(2016:2025, function(s) {
  d <- tryCatch(as.data.table(load_participation(s)), error = function(e) NULL)
  if (is.null(d)) { cat(s, "participation not available\n"); return(NULL) }
  keep <- intersect(c("nflverse_game_id", "play_id", "possession_team", "offense_players", "defense_players",
                      "n_defense", "was_pressure", "defense_personnel", "defenders_in_box",
                      "number_of_pass_rushers"), names(d))
  cat(s, nrow(d), "participation rows\n")
  d[, ..keep][, season := s]
}), fill = TRUE)
saveRDS(part, file.path(raw_dir, "participation_2016_2025.rds"))

players <- as.data.table(load_players())[, .(gsis_id, display_name, position)]
saveRDS(players, file.path(raw_dir, "players.rds"))
cat("Done\n")

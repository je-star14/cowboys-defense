# Reads config.yml from the project root and sets the constants the scripts use.
# Sourced by R/analysis_helpers.R, R/fetch_data.R and R/run_all.R.

CFG <- config::get(file = "config.yml")

SEASONS      <- CFG$seasons$first:CFG$seasons$last
PART_SEASONS <- CFG$seasons$first:CFG$seasons$last_participation
FOCUS        <- unlist(CFG$focus_seasons)
PARSONS      <- CFG$parsons$id
PARSONS_DAL  <- CFG$parsons$dallas_first:CFG$parsons$dallas_last
WP_LO        <- CFG$competitive_wp[[1]]
WP_HI        <- CFG$competitive_wp[[2]]
MIN_ON       <- CFG$stint_min_snaps$min_on
MIN_OFF      <- CFG$stint_min_snaps$min_off
SEED         <- CFG$seed

RAW  <- CFG$paths$raw
PROC <- CFG$paths$processed
OUT  <- CFG$paths$outputs
PBP_FILE     <- file.path(RAW, sprintf("pbp_%d_%d.rds", min(SEASONS), max(SEASONS)))
PART_FILE    <- file.path(RAW, sprintf("participation_%d_%d.rds", min(PART_SEASONS), max(PART_SEASONS)))
PLAYERS_FILE <- file.path(RAW, "players.rds")

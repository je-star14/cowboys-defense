# Run the whole pipeline from the project root: Rscript R/run_all.R
# Skips the download if data/raw/pbp_2016_2026.rds and participation already exist
# (delete them to refresh). Then runs the tests.

steps <- c("fetch_data.R", "01_build.R", "02_win_model.R", "03_parsons_onoff.R",
           "04_league_onoff.R", "05_parsons_points.R", "06_charts.R", "07_player_leaderboard.R",
           "08_extra_charts.R", "09_leaderboard_correction.R", "10_ridge_plus_minus.R",
           "11_ridge_stats_prior.R")
if (all(file.exists(file.path("data", "raw", c("pbp_2016_2026.rds", "participation_2016_2025.rds", "players.rds")))))
  steps <- steps[-1]
for (s in steps) {
  cat("\n==== ", s, " ====\n")
  t0 <- Sys.time()
  status <- system2(file.path(R.home("bin"), "Rscript"), file.path("R", s))
  if (status != 0) stop(s, " failed")
  cat(s, "took", round(difftime(Sys.time(), t0, units = "secs")), "s\n")
}
cat("\n==== tests ====\n")
testthat::test_dir(file.path("tests", "testthat"), stop_on_failure = TRUE)

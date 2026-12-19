cfg_file <- file.path("..", "..", "config.yml")

test_that("config.yml loads and has every setting the scripts use", {
  cfg <- config::get(file = cfg_file)
  expect_true(all(c("seasons", "focus_seasons", "parsons", "competitive_wp",
                    "stint_min_snaps", "seed", "paths") %in% names(cfg)))
  expect_true(all(c("raw", "processed", "outputs") %in% names(cfg$paths)))
})

test_that("config.yml values are in sensible ranges", {
  cfg <- config::get(file = cfg_file)
  expect_lte(cfg$seasons$first, cfg$seasons$last_participation)
  expect_lte(cfg$seasons$last_participation, cfg$seasons$last)
  expect_true(all(unlist(cfg$focus_seasons) %in% cfg$seasons$first:cfg$seasons$last))
  wp <- unlist(cfg$competitive_wp)
  expect_length(wp, 2)
  expect_true(wp[1] > 0 && wp[1] < wp[2] && wp[2] < 1)
  expect_gt(cfg$stint_min_snaps$min_on, cfg$stint_min_snaps$min_off)
})

test_that("R/config.R builds the constants and file names from config.yml", {
  old <- setwd(file.path("..", ".."))
  on.exit(setwd(old))
  env <- new.env()
  sys.source(file.path("R", "config.R"), envir = env)
  expect_equal(env$SEASONS, 2016:2026)
  expect_equal(env$PART_SEASONS, 2016:2025)
  expect_equal(env$PARSONS_DAL, 2021:2024)
  expect_equal(c(env$WP_LO, env$WP_HI), c(0.05, 0.95))
  expect_equal(basename(env$PBP_FILE), "pbp_2016_2026.rds")
  expect_equal(basename(env$PART_FILE), "participation_2016_2025.rds")
})

test_that("the snap thresholds come through as numbers (YAML reads bare on / off keys as true / false)", {
  old <- setwd(file.path("..", ".."))
  on.exit(setwd(old))
  env <- new.env()
  sys.source(file.path("R", "config.R"), envir = env)
  expect_equal(c(env$MIN_ON, env$MIN_OFF), c(1500, 200))
  expect_equal(env$SEED, 2026)
  expect_equal(env$PARSONS, "00-0036932")
})

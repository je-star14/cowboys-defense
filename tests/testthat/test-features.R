source(file.path("..", "..", "R", "features.R"))

test_that("classify_play separates offense, special teams and other", {
  pt <- c("pass", "run", "field_goal", "punt", "no_play", "qb_kneel", "run", "pass", NA)
  st <- c(0, 0, NA, 1, 0, 0, 0, 0, NA)   # blocked FG with special_teams_play missing
  kneel <- c(0, 0, 0, 0, 0, 1, 0, 0, 0)
  two <- c(0, 0, 0, 0, 0, 0, 1, 0, 0)
  spike <- c(0, 0, 0, 0, 0, 0, 0, 1, 0)
  expect_equal(classify_play(pt, st, kneel, spike, two),
               c("offense", "offense", "special_teams", "special_teams", "other",
                 "other", "other", "other", "other"))
})

test_that("classify_play treats NA flags as 0", {
  expect_equal(classify_play(c("pass", "run"), NA, NA, NA, NA), c("offense", "offense"))
})

toy_pbp <- function() {
  data.table(game_id = "g1", season = 2025, season_type = "REG", week = 1,
             home_team = "DAL", away_team = "NYG", home_score = 20, away_score = 24, result = -4,
             play_id = 1:5,
             posteam = c("DAL", "DAL", "NYG", "NYG", "DAL"),
             defteam = c("NYG", "NYG", "DAL", "DAL", "NYG"),
             epa = c(0.5, -0.2, 1.0, 0.3, 0.4),
             success = c(1, 0, 1, 1, NA),
             kind = c("offense", "offense", "offense", "offense", "special_teams"))
}

test_that("team_game_table sums EPA by side, signs special teams, sets result", {
  tg <- team_game_table(toy_pbp())
  dal <- tg[team == "DAL"]; nyg <- tg[team == "NYG"]
  expect_equal(nrow(tg), 2)
  expect_equal(dal$off_epa, 0.3); expect_equal(dal$off_plays, 2L)
  expect_equal(dal$def_epa, 1.3); expect_equal(dal$def_plays, 2L)
  expect_equal(dal$st_epa, 0.4); expect_equal(nyg$st_epa, -0.4)
  expect_equal(nyg$off_epa, dal$def_epa)
  expect_equal(c(dal$win, nyg$win), c(0, 1))
  expect_equal(c(dal$home, nyg$home), c(1L, 0L))
  expect_equal(c(dal$pf, dal$pa), c(20, 24))
})

test_that("team_game_table gives 0 special teams EPA when there are no kicks, and ties 0.5", {
  p <- toy_pbp()[kind == "offense"][, `:=`(home_score = 21, away_score = 21, result = 0)]
  tg <- team_game_table(p)
  expect_equal(tg$st_epa, c(0, 0))
  expect_equal(tg$win, c(0.5, 0.5))
})

test_that("loo_mean drops the row's own contribution", {
  # Team A season: games with 10/20, 30/40, 20/40 (sum 60 over 100)
  expect_equal(loo_mean(c(10, 30, 20, 5), c(20, 40, 40, 10), c("A", "A", "A", "B")),
               c(50 / 80, 30 / 60, 40 / 60, NA))
})

test_that("win_count_dist is exact for small cases", {
  expect_equal(win_count_dist(c(0.5, 0.5)), c(0.25, 0.5, 0.25))
  expect_equal(win_count_dist(numeric(0)), 1)
  expect_equal(sum(win_count_dist(runif(17))), 1)
  expect_equal(prob_at_most(c(0.5, 0.5), 0), 0.25)
  expect_equal(prob_at_most(c(0.5, 0.5), 1.5), 0.75)   # a tie floors to 1 win
  expect_equal(prob_at_most(c(0.2, 0.9), 2), 1)
})

test_that("pythag is 0.5 for equal points and the exponent fit recovers a known value", {
  expect_equal(pythag(300, 300), 0.5)
  pf <- c(400, 350, 300, 280, 450); pa <- c(300, 330, 360, 400, 280)
  expect_equal(fit_pythag_exponent(pf, pa, pythag(pf, pa, 2.6)), 2.6, tolerance = 1e-3)
})

test_that("on_field matches ids exactly as substrings and keeps NA", {
  s <- c("00-0036932;00-0031234", "00-0031234", NA, "")
  expect_equal(on_field(s, "00-0036932"), c(TRUE, FALSE, NA, FALSE))
})

test_that("competitive drops garbage time and missing WP", {
  expect_equal(competitive(c(0.01, 0.05, 0.5, 0.96, NA)), c(FALSE, TRUE, TRUE, FALSE, FALSE))
})

test_that("wins_per_point recovers a linear slope", {
  pd <- c(-100, -50, 0, 50, 100)
  wins <- 8.5 + pd / 30
  expect_equal(wins_per_point(wins, 17, pd + 350, rep(350, 5)), 1 / 30, tolerance = 1e-8)
})

test_that("p_vs_draws averages over draws and equals plogis for a single draw", {
  expect_equal(p_vs_draws(c(0, 1), -0.5, 0), plogis(c(0, 1)))
  expect_equal(p_vs_draws(0, -1, c(-2, 2)), mean(plogis(c(2, -2))))
  expect_equal(p_vs_draws(0, -1, c(-2, 2)), 0.5)
})

test_that("average_defense_draws removes team means and keeps the league mean", {
  x <- c(1, 3, 10, 14)   # team A mean 2, team B mean 12, league mean 7
  out <- average_defense_draws(x, c("A", "A", "B", "B"), 2025)
  expect_equal(out, c(6, 8, 5, 9))
  expect_equal(mean(out), 7)
})

test_that("onoff_from_sums gives on minus off, NA when a side is empty", {
  # on: 2 plays summing 1 (mean 0.5); team: 5 plays summing 4 -> off 3 plays summing 3 (mean 1)
  expect_equal(onoff_from_sums(c(1, 1, 1), c(2, 5, 0), c(4, 4, 4), c(5, 5, 5)), c(-0.5, NA, NA))
})

test_that("split_half_calibration recovers true-effect variance and noise scale", {
  set.seed(1)
  n <- 20000
  true <- rnorm(n, 0, 0.05)
  base <- rep(0.01, n)                       # naive variance; real noise variance is 2x
  a <- true + rnorm(n, 0, sqrt(0.02)); b <- true + rnorm(n, 0, sqrt(0.02))
  cal <- split_half_calibration(a, b, base, base)
  expect_equal(cal$tau2, 0.0025, tolerance = 0.15)
  expect_equal(cal$k, 2, tolerance = 0.05)
})

test_that("eb_shrink pulls noisy estimates further towards the prior mean", {
  expect_equal(eb_shrink(c(1, 1), c(1, 3), 0, 1), c(0.5, 0.25))
  expect_equal(eb_shrink(2, 1, 1, 0), 1)
})

test_that("pooled_tau2 is the stint-weighted mean covariance, floored at 0", {
  expect_equal(pooled_tau2(c(4, 1), c(1, 2)), 2)
  expect_equal(pooled_tau2(c(-4, 1), c(1, 1)), 0)
})

test_that("cor_diff_p separates equal from clearly different correlations", {
  expect_equal(cor_diff_p(0.3, 100, 0.3, 200), 1)
  expect_lt(cor_diff_p(0.8, 200, 0.1, 200), 0.001)
})

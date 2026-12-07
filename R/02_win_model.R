# Question 1: how many wins has the Dallas defence cost?
# Team-game model: P(win) ~ offence EPA + defence EPA allowed + special-teams EPA + home.
# Each Dallas game is re-run with that season's league-average defence in place of Dallas's.
# Outputs: win_model_comparison.csv, win_model_calibration.csv, win_model_coefs.csv,
#          team_season_wins.csv (every team-season), dallas_wins.csv, dallas_games.csv,
#          pythag_check.csv, great_offence_bad_defence.csv

source(file.path("R", "analysis_helpers.R"))
suppressPackageStartupMessages({ library(xgboost); library(lightgbm); library(ranger) })

tg <- readRDS(file.path(PROC, "team_games.rds"))[season_type == "REG"]
# League-average defence for that season, per game (the mean EPA allowed equals the mean EPA
# gained, since they are the same plays).
tg[, lg_def_epa := mean(def_epa), by = season]
fit_d <- tg[win != 0.5]
form <- win ~ off_epa + def_epa + st_epa + home

# ---- Model comparison, leave-one-season-out -------------------------------------------------
X_COLS <- c("off_epa", "def_epa", "st_epa", "home")
logloss <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(y * log(p) + (1 - y) * log(1 - p)) }
cv <- rbindlist(lapply(unique(fit_d$season), function(s) {
  tr <- fit_d[season != s]; te <- fit_d[season == s]
  Xtr <- as.matrix(tr[, ..X_COLS]); Xte <- as.matrix(te[, ..X_COLS])
  set.seed(2026)
  preds <- list(
    `Baseline (home only)` = predict(glm(win ~ home, binomial, tr), te, type = "response"),
    `Logistic regression` = predict(glm(form, binomial, tr), te, type = "response"),
    XGBoost = predict(xgboost(Xtr, factor(tr$win), nrounds = 300, learning_rate = 0.03,
                              max_depth = 3, verbosity = 0, nthreads = 1), Xte),
    LightGBM = predict(lgb.train(list(objective = "binary", learning_rate = 0.03, num_leaves = 7,
                                      min_data_in_leaf = 40, verbose = -1, num_threads = 1),
                                 lgb.Dataset(Xtr, label = tr$win), nrounds = 300), Xte),
    `Random forest` = predict(ranger(factor(win) ~ ., data = tr[, c(X_COLS, "win"), with = FALSE],
                                     probability = TRUE, num.trees = 500, min.node.size = 20,
                                     seed = 2026, num.threads = 1), te)$predictions[, "1"])
  rbindlist(lapply(names(preds), function(m) data.table(season = s, model = m, y = te$win, p = preds[[m]])))
}))
comp <- cv[, .(log_loss = logloss(y, p), brier = mean((y - p)^2), accuracy = mean((p > 0.5) == y)), by = model][order(log_loss)]
print(comp)
fwrite(comp, file.path(OUT, "win_model_comparison.csv"))
calib <- cv[model == "Logistic regression"][, bin := cut(p, seq(0, 1, 0.1), include.lowest = TRUE)][
  , .(games = .N, mean_pred = mean(p), actual = mean(y)), by = bin][order(bin)]
fwrite(calib, file.path(OUT, "win_model_calibration.csv"))
print(calib)

# ---- Final model and counterfactual ---------------------------------------------------------
# Logistic is used for the counterfactual: it beats the tree models out of sample, it is smooth
# (trees give flat steps when one input is swapped), and its coefficients say how many EPA
# points of defence equal one point of offence. Every game appears twice (once per team), so the
# fit is symmetric by construction; the standard errors are not used.
m <- glm(form, binomial, fit_d)
co <- data.table(term = names(coef(m)), estimate = coef(m))
print(co); fwrite(co, file.path(OUT, "win_model_coefs.csv"))
b <- coef(m)

tg[, p_model := predict(m, tg, type = "response")]
# Re-simulate each game against a league-average defence. One fixed average EPA value would give
# an average defence the same game every week; instead each game is averaged over every
# game-by-game performance of an average defence that season (team quality removed, swings kept).
tg[, def_draw := average_defence_draws(def_epa, team, season)]
tg[, off_draw := average_defence_draws(off_epa, team, season)]
lp_no_def <- predict(m, copy(tg)[, def_epa := 0])
lp_no_off <- predict(m, copy(tg)[, off_epa := 0])
tg[, `:=`(p_offence = NA_real_, p_defence = NA_real_)]
for (s_ in unique(tg$season)) {
  ix <- which(tg$season == s_)
  set(tg, ix, "p_offence", p_vs_draws(lp_no_def[ix], b[["def_epa"]], tg$def_draw[ix]))
  # League-average offence with the team's own defence (for the defence-only view).
  set(tg, ix, "p_defence", p_vs_draws(lp_no_off[ix], b[["off_epa"]], tg$off_draw[ix]))
}
# Sensitivity: the same counterfactual with one fixed league-average EPA value.
tg[, p_offence_fixed := predict(m, copy(tg)[, def_epa := lg_def_epa], type = "response")]

ts <- tg[, .(games = .N, wins = sum(win), model_wins = sum(p_model), offence_wins = sum(p_offence),
             defence_only_wins = sum(p_defence), offence_wins_fixed = sum(p_offence_fixed),
             opp_off_q = mean(opp_off_quality, na.rm = TRUE),
             off_epa_pp = sum(off_epa) / sum(off_plays), def_epa_pp = sum(def_epa) / sum(def_plays),
             pf = sum(pf), pa = sum(pa),
             p_at_most = prob_at_most(p_offence, sum(win))), by = .(season, team)]
# Defence adjusted for the offences faced: EPA/play allowed minus the opponents' usual EPA/play.
ts[, def_epa_adj := def_epa_pp - opp_off_q]
ts[, `:=`(off_rank = frank(-off_epa_pp, ties.method = "min"),
          def_rank = frank(def_epa_pp, ties.method = "min"),
          def_adj_rank = frank(def_epa_adj, ties.method = "min"),
          ppg_rank = frank(-pf / games, ties.method = "min")), by = season]
ts[, `:=`(wins_lost_to_defence = offence_wins - model_wins,   # defence effect in the model
          gap_offence_v_actual = offence_wins - wins)]          # headline: offence-implied v actual
ts[, gap_per17 := gap_offence_v_actual / games * 17]
ts[, def_cost_per17 := wins_lost_to_defence / games * 17]
ts[, gap_rank := frank(-gap_per17, ties.method = "min")]
ts[, def_cost_rank := frank(-def_cost_per17, ties.method = "min")]
ts[, one_in := round(1 / p_at_most)]
setorder(ts, season, team)
fwrite(ts, file.path(OUT, "team_season_wins.csv"))

dal <- ts[team == "DAL"]
fwrite(dal, file.path(OUT, "dallas_wins.csv"))
print(dal[, .(season, games, wins, model_wins, offence_wins, wins_lost_to_defence, gap_offence_v_actual,
              off_rank, ppg_rank, def_rank, def_adj_rank, gap_rank, def_cost_rank, one_in, offence_wins_fixed)])
fwrite(tg[team == "DAL" & season %in% FOCUS,
          .(season, week, opp, home, pf, pa, win, off_epa, def_epa, st_epa, lg_def_epa, p_model, p_offence)],
       file.path(OUT, "dallas_games.csv"))

# ---- Great offence, bad defence: every team-season ------------------------------------------
gobd <- ts[off_rank <= 8][order(-gap_per17)]
gobd[, rank_among_top8_offences := .I]
fwrite(gobd[, .(rank_among_top8_offences, season, team, games, wins, offence_wins, model_wins,
                gap_offence_v_actual, gap_per17, wins_lost_to_defence, off_rank, def_rank, gap_rank)],
       file.path(OUT, "great_offence_bad_defence.csv"))
cat("\nTop 10 gaps among top-8 offences (per 17 games):\n")
print(head(gobd[, .(rank_among_top8_offences, season, team, wins, offence_wins = round(offence_wins, 1),
                    gap_per17 = round(gap_per17, 2), off_rank, def_rank)], 12))
cat("All team-seasons:", nrow(ts), " top-8 offence team-seasons:", nrow(gobd), "\n")
print(gobd[team == "DAL", .(rank_among_top8_offences, season, gap_per17, gap_rank)])

# ---- Pythagorean cross-check ----------------------------------------------------------------
ts[, win_share := wins / games]
expo <- fit_pythag_exponent(ts$pf, ts$pa, ts$win_share)
lg_pa <- tg[, .(lg_pa_pg = mean(pa)), by = season]
ts2 <- merge(ts, lg_pa, by = "season")
ts2[, `:=`(pythag_wins = pythag(pf, pa, expo) * games,
           pythag_offence_wins = pythag(pf, lg_pa_pg * games, expo) * games)]
py <- ts2[team == "DAL", .(season, games, wins, pf, pa, lg_pa = lg_pa_pg * games,
                           pythag_wins, pythag_offence_wins, exponent = expo)]
print(py); fwrite(py, file.path(OUT, "pythag_check.csv"))

# Points-to-wins conversion used for Question 2 (wins per point of season point differential).
wpp <- ts[season < 2026, wins_per_point(wins, games, pf, pa)]
fwrite(data.table(wins_per_point = wpp, points_per_win = 1 / wpp, exponent = expo),
       file.path(OUT, "conversion_rates.csv"))
cat("Points per win:", round(1 / wpp, 1), "\n")

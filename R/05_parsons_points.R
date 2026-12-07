# Question 2, part 2: team defences before and after Parsons moved, and his effect in points
# and wins per season.
# Outputs: defence_by_season.csv (DAL and GB 2019-2026), before_after.csv, parsons_value.csv

source(file.path("R", "analysis_helpers.R"))
ts <- fread(file.path(OUT, "team_season_wins.csv"))
conv <- fread(file.path(OUT, "conversion_rates.csv"))
adj <- fread(file.path(OUT, "parsons_adjusted.csv"))
snaps <- fread(file.path(OUT, "parsons_snaps.csv"))
stints <- fread(file.path(OUT, "league_onoff_stints.csv"))
onoff <- fread(file.path(OUT, "parsons_onoff.csv"))

ts[, def_plays_pg := NA_real_]
tg <- readRDS(file.path(PROC, "team_games.rds"))[season_type == "REG"]
dp <- tg[, .(def_plays = sum(def_plays), games = .N), by = .(season, team)]
ts <- merge(ts, dp[, .(season, team, def_plays)], by = c("season", "team"))

dfs <- ts[team %in% c("DAL", "GB") & season >= 2019,
          .(team, season, games, def_epa_pp, def_rank, def_epa_adj, def_adj_rank, pa_pg = pa / games, def_plays)]
dfs[, parsons := (team == "DAL" & season %in% PARSONS_DAL) | (team == "GB" & season >= 2025)]
fwrite(dfs, file.path(OUT, "defence_by_season.csv"))
print(dfs)

# Before / after, per play and over a 17-game season of plays.
plays17 <- ts[season < 2026, mean(def_plays / games) * 17]
ba <- rbind(
  dfs[team == "DAL", .(team = "DAL", period = fifelse(season %in% PARSONS_DAL, "With Parsons (2021-24)",
                                                      fifelse(season >= 2025, "After (2025-26)", "Before (2019-20)")),
                       def_epa_pp, def_epa_adj, def_rank, def_plays)],
  dfs[team == "GB", .(team = "GB", period = fifelse(season >= 2025, "With Parsons (2025-26)",
                                                    fifelse(season >= 2023, "Before (2023-24)", "Before (2019-22)")),
                      def_epa_pp, def_epa_adj, def_rank, def_plays)])
ba <- ba[, .(seasons = .N, def_epa_pp = weighted.mean(def_epa_pp, def_plays),
             def_epa_adj = weighted.mean(def_epa_adj, def_plays), avg_rank = mean(def_rank)), by = .(team, period)]
fwrite(ba, file.path(OUT, "before_after.csv"))
print(ba)

dal_change <- ba[team == "DAL" & period == "After (2025-26)", def_epa_pp] - ba[team == "DAL" & period == "With Parsons (2021-24)", def_epa_pp]
dal_change24 <- ba[team == "DAL" & period == "After (2025-26)", def_epa_pp] - dfs[team == "DAL" & season == 2024, def_epa_pp]
gb_change <- ba[team == "GB" & period == "With Parsons (2025-26)", def_epa_pp] - ba[team == "GB" & period == "Before (2023-24)", def_epa_pp]

# Points and wins per season. On-field snaps per season while in Dallas (every snap, not only
# competitive ones), from the participation data.
on_per_season <- snaps[stint == "Dallas 2021-24", mean(on)]
ppw <- conv$points_per_win
main <- onoff[stint == "Dallas 2021-24" & grepl("main", version) & outcome == "EPA per play"]
typical <- stints[, mean(gap)]
par_st <- adj[level == "Stint" & defteam == "DAL"]
raw_rank <- stints[, frank(raw_vs_typical, ties.method = "min")][stints$pid == "00-0036932" & stints$defteam == "DAL"]
val <- data.table(
  measure = c("Raw same-game gap (main model)",
              "Raw gap minus the typical starter's gap",
              "Adjusted for sample size, v typical starter (headline)",
              "Dallas team change after he left (2021-24 to 2025-26)",
              "Dallas team change, 2024 (with him, 13 games) to 2025-26",
              "Green Bay team change after he arrived (2023-24 to 2025-26)"),
  epa_per_play = c(main$effect, main$effect - typical, par_st$vs_typical, -dal_change, -dal_change24, gb_change),
  plays_per_season = c(rep(on_per_season, 3), plays17, plays17, plays17))
val[, points_per_season := -epa_per_play * plays_per_season]
val[, wins_per_season := points_per_season / ppw]
val[, `:=`(points_per_win = ppw, raw_rank_of_stints = raw_rank, adjusted_rank_of_stints = par_st$rank_all,
           stints = nrow(stints))]
fwrite(val, file.path(OUT, "parsons_value.csv"))
print(val)

# ---- How much heavy lifting? Dallas 2021-24 with and without his share --------------------------
# Competitive snaps, all teams, EPA allowed per play. "Without his adjusted effect" adds back the
# 0.017 EPA per play on the share of snaps he played, then re-ranks Dallas among 32 teams.
PARSONS <- "00-0036932"
dp <- readRDS(file.path(PROC, "def_plays.rds"))[competitive(wp)]
team_s <- dp[, .(epa_pp = mean(epa)), by = .(season, defteam)]
lg <- dp[, .(league = mean(epa)), by = season]
dal <- dp[defteam == "DAL" & season %in% PARSONS_DAL][, on := on_field(defense_players, PARSONS)]
hl <- dal[, .(team_all = mean(epa), with_him_on = mean(epa[on]), with_him_off = mean(epa[!on]),
              on_share = mean(on), snaps = .N), by = season]
hl <- merge(hl, lg, by = "season")
hl[, without_adjusted := team_all - par_st$vs_typical * on_share]   # vs_typical is negative (good)
rank_in <- function(s, x) { o <- team_s[season == s & defteam != "DAL", epa_pp]; sum(o < x) + 1L }
hl[, `:=`(rank_actual = mapply(rank_in, season, team_all),
          rank_without_adjusted = mapply(rank_in, season, without_adjusted),
          rank_with_him_on = mapply(rank_in, season, with_him_on),
          rank_with_him_off = mapply(rank_in, season, with_him_off))]
hl[, `:=`(points_v_league = (team_all - league) * plays17,
          parsons_points = -par_st$vs_typical * on_share * plays17)]
hl[, parsons_share_of_gap := fifelse(points_v_league > 0, parsons_points / points_v_league, NA_real_)]
fwrite(hl, file.path(OUT, "parsons_heavy_lifting.csv"))
print(hl)

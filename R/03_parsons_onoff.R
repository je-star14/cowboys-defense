# Question 2: Micah Parsons on and off the field.
# Dallas defensive snaps 2021-2024 and Green Bay 2025 (participation data stops at 2025).
# Outputs: parsons_snaps.csv, parsons_onoff.csv (every model version, with game-bootstrap
#          intervals), parsons_onoff_by_season.csv, parsons_drives.csv, data/processed/def_plays.rds

source(file.path("R", "analysis_helpers.R"))
source(file.path("R", "models.R"))
PARSONS <- "00-0036932"

plays <- readRDS(file.path(PROC, "plays.rds"))[season_type == "REG" & season <= 2025]
part <- readRDS(file.path("data", "raw", "participation_2016_2025.rds"))
d <- merge(plays, part[, .(game_id = nflverse_game_id, play_id, offense_players, defense_players, was_pressure)],
           by = c("game_id", "play_id"), all.x = TRUE)
d <- d[!is.na(defense_players) & defense_players != ""]
d[, sack_or_hit := fifelse(qb_dropback == 1, as.numeric(sack == 1 | qb_hit == 1), NA_real_)]
d[, pressure := fifelse(qb_dropback == 1 & !is.na(was_pressure), as.numeric(was_pressure), NA_real_)]
d <- add_situation(d)
saveRDS(d[, .(game_id, play_id, season, week, posteam, defteam, offense_players, defense_players, epa, success,
              sack_or_hit, pressure, qb_dropback, down_f, log_togo, field_bin, score_c, qtr_f,
              wp_c, late_half, log_drive_play, off_quality, wp, fixed_drive, fixed_drive_result)],
        file.path(PROC, "def_plays.rds"))

stints <- list(list(team = "DAL", seasons = PARSONS_DAL, label = "Dallas 2021-24"),
               list(team = "GB", seasons = 2025, label = "Green Bay 2025"))
OUTCOMES <- c(epa = "EPA per play", success = "Success rate", sack_or_hit = "Sack or QB hit rate",
              pressure = "Pressure rate")

res <- list(); by_season <- list(); snaps <- list(); drives <- list()
for (st in stints) {
  x <- d[defteam == st$team & season %in% st$seasons]
  x[, on := on_field(defense_players, PARSONS)]
  x[, played := any(on), by = game_id]
  snaps[[st$label]] <- x[, .(team_plays = .N, on = sum(on), off_in_games_played = sum(!on & played),
                             off_in_games_missed = sum(!played), games = uniqueN(game_id),
                             games_played = uniqueN(game_id[played])), by = season][, stint := st$label]
  inplay <- x[played == TRUE]
  comp <- inplay[competitive(wp)]
  versions <- list(
    list(name = "1 Raw: on v off, every snap", data = x, type = "raw"),
    list(name = "2 Situation + opponent offence, every snap", data = x, type = "controls"),
    list(name = "3 Same game only (games he played) + situation", data = inplay, type = "within"),
    list(name = "4 Same game + situation, competitive snaps (main)", data = comp, type = "within"))
  for (v in versions) for (o in names(OUTCOMES)) {
    est <- onoff_fit(v$data, o, v$type)
    bt <- if (grepl("main", v$name)) onoff_boot(v$data, o, v$type, B = 300) else NA_real_
    on_mean <- v$data[on == TRUE, mean(get(o), na.rm = TRUE)]
    off_mean <- v$data[on == FALSE, mean(get(o), na.rm = TRUE)]
    res[[length(res) + 1]] <- data.table(
      stint = st$label, version = v$name, outcome = OUTCOMES[[o]], on_raw = on_mean, off_raw = off_mean,
      n_on = v$data[on == TRUE & !is.na(get(o)), .N], n_off = v$data[on == FALSE & !is.na(get(o)), .N],
      effect = est, boot_se = if (all(is.na(bt))) NA_real_ else sd(bt, na.rm = TRUE),
      lo90 = if (all(is.na(bt))) NA_real_ else quantile(bt, 0.05, na.rm = TRUE),
      hi90 = if (all(is.na(bt))) NA_real_ else quantile(bt, 0.95, na.rm = TRUE),
      share_better = if (all(is.na(bt))) NA_real_ else
        mean(if (o == "epa" || o == "success") bt < 0 else bt > 0, na.rm = TRUE))
  }
  for (s_ in st$seasons) {
    y <- comp[season == s_]
    by_season[[length(by_season) + 1]] <- data.table(
      stint = st$label, season = s_, on_snaps = y[on == TRUE, .N], off_snaps = y[on == FALSE, .N],
      epa_on = y[on == TRUE, mean(epa)], epa_off = y[on == FALSE, mean(epa)],
      epa_effect = onoff_fit(y, "epa", "within"), success_effect = onoff_fit(y, "success", "within"),
      pressure_on = y[on == TRUE, mean(pressure, na.rm = TRUE)], pressure_off = y[on == FALSE, mean(pressure, na.rm = TRUE)])
  }
  # Points allowed per drive, drives with him on for 75%+ of snaps v 25% or fewer (descriptive).
  dr <- x[, .(share_on = mean(on), result = fixed_drive_result[1], played = played[1]),
          by = .(game_id, fixed_drive)]
  dr[, pts := fcase(result == "Touchdown", 7, result == "Field goal", 3, result == "Opp touchdown", -7,
                    result == "Safety", -2, default = 0)]
  dr[, group := fcase(share_on >= 0.75, "On (75%+ of snaps)", share_on <= 0.25, "Off (25% or fewer)",
                      default = "Mixed")]
  drives[[st$label]] <- dr[, .(drives = .N, points_per_drive = mean(pts),
                               td_rate = mean(result == "Touchdown")), by = group][, stint := st$label]
}
res <- rbindlist(res); by_season <- rbindlist(by_season)
snaps <- rbindlist(snaps); drives <- rbindlist(drives)
fwrite(res, file.path(OUT, "parsons_onoff.csv"))
fwrite(by_season, file.path(OUT, "parsons_onoff_by_season.csv"))
fwrite(snaps, file.path(OUT, "parsons_snaps.csv"))
fwrite(drives, file.path(OUT, "parsons_drives.csv"))
print(snaps); print(drives)
print(res[, .(stint, version = substr(version, 1, 30), outcome, on_raw = round(on_raw, 3), off_raw = round(off_raw, 3),
              n_on, n_off, effect = round(effect, 3), lo90 = round(lo90, 3), hi90 = round(hi90, 3), share_better)])
print(by_season)

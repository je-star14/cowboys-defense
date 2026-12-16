# Charts for the README (plain terms, no intervals):
# 1. dallas_expected_v_actual.png   wins with a league-average defense v actual, by season
# 2. great_offense_bad_defense.png  biggest gaps among top-8 offenses, 2016-2026
# 3. parsons_onoff.png              Dallas 2021-24 and Green Bay 2025, on v off
# 4. parsons_league_gaps.png        Parsons' raw on/off gap against 490 defender stints
# 5. defense_by_season.png          Dallas and Green Bay defense by season, Parsons seasons marked
# 6. win_model_calibration.png      diagnostic

source(file.path("R", "analysis_helpers.R"))
dal <- fread(file.path(OUT, "dallas_wins.csv"))
gobd <- fread(file.path(OUT, "great_offense_bad_defense.csv"))
onoff <- fread(file.path(OUT, "parsons_onoff.csv"))
stints <- fread(file.path(OUT, "league_onoff_stints.csv"))
dfs <- fread(file.path(OUT, "defense_by_season.csv"))
calib <- fread(file.path(OUT, "win_model_calibration.csv"))

# ---- 1. Headline: expected v actual Dallas wins ---------------------------------------------
d1 <- dal[, .(season, games, Actual = wins, `With a league-average defense` = offense_wins, gap = offense_wins - wins,
              one_in, off_rank, def_rank)]
d1[, lab := sprintf("%d\n(%d games)", season, games)]
d1[, lab := factor(lab, lab)]
dl <- melt(d1, id.vars = c("season", "lab", "gap", "games", "one_in", "off_rank", "def_rank"),
           variable.name = "series", value.name = "wins")
dl[, series := factor(series, c("With a league-average defense", "Actual"))]
ann <- d1[season %in% FOCUS]
ann[, txt := sprintf("%.1f wins lost\noffense %s, defense %s\nabout 1 in %d", gap, ordinal(off_rank), ordinal(def_rank), one_in)]
p1 <- ggplot(dl, aes(lab, wins)) +
  geom_segment(data = d1, aes(x = lab, xend = lab, y = Actual, yend = `With a league-average defense`),
               colour = "#cfcfcf", linewidth = 1.2) +
  geom_point(aes(colour = series), size = 3.6) +
  geom_text(data = ann, aes(x = lab, y = `With a league-average defense` + 1.4, label = txt),
            size = 3, colour = COL_TEXT, lineheight = 0.9, vjust = 0, hjust = 0.6) +
  scale_colour_manual(values = c(COL_ALT, COL_FOCUS), name = NULL) +
  scale_y_continuous(limits = c(4, 15), breaks = seq(4, 14, 2)) +
  scale_x_discrete(expand = expansion(add = c(0.6, 1.3))) +
  labs(title = "Dallas would have won about 3 more games a year with an average defense",
       subtitle = "Dallas wins each regular season: actual, and with the same offense and special teams but a league-average defense.\n2026 runs through week 12. 'About 1 in X' = how often an average defense with this offense would win this few.",
       x = NULL, y = "Wins",
       caption = "Team-game model: win ~ offense EPA + defense EPA allowed + special-teams EPA + home, 2016-2026. Each game is re-run against every\ngame-by-game performance of a league-average defense that season. Ranks are EPA per play among 32 teams.") +
  theme_proj() + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = 8))
ggsave(file.path(OUT, "dallas_expected_v_actual.png"), p1, width = 11, height = 5.8, dpi = 150)

# ---- 2. Great offense, bad defense ----------------------------------------------------------
g <- head(gobd, 12)
g[, lab := sprintf("%d %s  (offense %s, defense %s)", season, team, ordinal(off_rank), ordinal(def_rank))]
g[, lab := factor(lab, rev(lab))]
g[, dal := team == "DAL" & season %in% FOCUS]
p2 <- ggplot(g, aes(gap_per17, lab, fill = dal)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.1f", gap_per17)), hjust = -0.2, size = 3.3, colour = COL_TEXT) +
  scale_fill_manual(values = c(`FALSE` = COL_LEAGUE, `TRUE` = COL_FOCUS), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Dallas 2026 and 2025: two of the three biggest 'great offense, bad defense' seasons since 2016",
       subtitle = sprintf("Wins with a league-average defense minus actual wins, per 17 games.
All %d team-seasons since 2016 with a top-8 offense (EPA per play); top 12 shown.", nrow(gobd)),
       x = "Wins lost, per 17 games", y = NULL,
       caption = "2026 through week 12, scaled to 17 games.") +
  theme_proj() + theme(panel.grid.major.y = element_blank(), plot.title.position = "plot")
ggsave(file.path(OUT, "great_offense_bad_defense.png"), p2, width = 10, height = 5.2, dpi = 150)

# ---- 3. Parsons on / off --------------------------------------------------------------------
m <- onoff[grepl("main", version) & outcome %in% c("EPA per play", "Success rate", "Pressure rate")]
ml <- melt(m[, .(stint, outcome, `Parsons on the field` = on_raw, `Parsons off the field` = off_raw)],
           id.vars = c("stint", "outcome"), variable.name = "series", value.name = "value")
ml[, outcome := factor(outcome, c("EPA per play", "Success rate", "Pressure rate"),
                       c("EPA allowed per play\n(lower is better)", "Offense success rate\n(lower is better)",
                         "Pressure rate on dropbacks\n(higher is better)"))]
ml[, txt := fifelse(grepl("EPA", outcome), sprintf("%+.2f", value), fmt_pct(value))]
p3 <- ggplot(ml, aes(stint, value, fill = series)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_hline(yintercept = 0, colour = "#bdbdbd", linewidth = 0.3) +
  geom_text(aes(label = txt, vjust = fifelse(value >= 0, -0.4, 1.3)),
            position = position_dodge(width = 0.75), size = 3.1, colour = COL_TEXT) +
  facet_wrap(~outcome, scales = "free_y") +
  scale_fill_manual(values = c(COL_FOCUS, COL_ALT), name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0.15, 0.15))) +
  labs(title = "With Parsons on the field, offenses did much worse and quarterbacks were pressured more",
       subtitle = "Dallas 2021-24 and Green Bay 2025 defensive snaps in games he played, competitive snaps only (offense win probability 5-95%).",
       x = NULL, y = NULL,
       caption = "Raw averages. On/off from nflverse participation data (no 2026 file yet). See the next chart for how much of the EPA gap is real.") +
  theme_proj() + theme(panel.grid.major.x = element_blank(), axis.text.y = element_blank(), panel.grid.major.y = element_blank())
ggsave(file.path(OUT, "parsons_onoff.png"), p3, width = 11, height = 4.8, dpi = 150)

# ---- 4. Parsons against every defender stint ------------------------------------------------
par_row <- stints[pid == "00-0036932" & defteam == "DAL"]
p4 <- ggplot(stints, aes(gap)) +
  geom_histogram(binwidth = 0.01, fill = COL_LEAGUE, colour = "white", linewidth = 0.3) +
  geom_vline(xintercept = par_row$gap, colour = COL_FOCUS, linewidth = 1) +
  geom_vline(xintercept = par_row$adjusted, colour = COL_ALT, linewidth = 1, linetype = "22") +
  annotate("text", x = par_row$gap, y = Inf, vjust = 1.5, hjust = -0.05, size = 3.2, colour = COL_TEXT,
           label = sprintf("Parsons raw: %.2f\nbiggest of %d", par_row$gap, nrow(stints))) +
  annotate("text", x = par_row$adjusted, y = Inf, vjust = 4.2, hjust = 1.05, size = 3.2, colour = COL_TEXT,
           label = sprintf("Adjusted for\nsample size: %.3f\n(%s of %d)", par_row$adjusted, ordinal(par_row$rank_all), nrow(stints))) +
  labs(title = "Parsons had the biggest on/off gap in the league, but most on/off gaps are noise",
       subtitle = sprintf("Same-game on/off gap in EPA allowed per play (negative = defense better with him on), %d defender stints 2016-2025.\nA player's gap in odd games barely predicts his gap in even games (correlation %.2f), so the adjusted figure pulls hard towards average.",
                          nrow(stints), fread(file.path(OUT, "onoff_calibration.csv"))$half_reliability[1]),
       x = "On minus off, EPA allowed per play", y = "Defender stints",
       caption = "Stint = one player with one team, all seasons pooled; at least 1,500 snaps on and 200 off the field in games he played.") +
  theme_proj()
ggsave(file.path(OUT, "parsons_league_gaps.png"), p4, width = 10, height = 5, dpi = 150)

# ---- 5. Defense by season -------------------------------------------------------------------
dfs[, team_lab := fifelse(team == "DAL", "Dallas", "Green Bay")]
p5 <- ggplot(dfs, aes(season, def_epa_pp, colour = team_lab)) +
  geom_hline(yintercept = 0, colour = COL_LEAGUE, linewidth = 0.4, linetype = "22") +
  geom_line(linewidth = 0.8) +
  geom_point(aes(shape = parsons), size = 3, fill = "white", stroke = 1.1) +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 21), labels = c("Without Parsons", "With Parsons"), name = NULL) +
  scale_colour_manual(values = c(Dallas = COL_FOCUS, `Green Bay` = COL_ALT), name = NULL) +
  scale_x_continuous(breaks = 2019:2026) +
  annotate("text", x = 2021.5, y = 0, label = "league average", vjust = -0.5, hjust = 0, size = 3, colour = "#666666") +
  labs(title = "Dallas collapsed in 2024 with Parsons still there; Green Bay got worse in his first season",
       subtitle = "EPA allowed per offensive play, regular season (lower is better). Filled points = seasons with Parsons. 2026 through week 12.",
       x = NULL, y = "EPA allowed per play",
       caption = "Team-level changes also reflect coaches, other players and opponents, so they are an outer bound, not his effect alone.") +
  theme_proj()
ggsave(file.path(OUT, "defense_by_season.png"), p5, width = 10, height = 5, dpi = 150)

# ---- 6. Calibration -------------------------------------------------------------------------
p6 <- ggplot(calib, aes(mean_pred, actual)) +
  geom_abline(colour = COL_LEAGUE, linetype = "22") +
  geom_point(aes(size = games), colour = COL_FOCUS) +
  scale_size_area(max_size = 7, name = "Games") +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(title = "Win model calibration (leave-one-season-out)", x = "Predicted win chance", y = "Actual win share") +
  theme_proj()
ggsave(file.path(OUT, "win_model_calibration.png"), p6, width = 6, height = 6, dpi = 150)
cat("charts done\n")

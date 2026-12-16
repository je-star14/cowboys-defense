# Extra charts:
# 1. dallas_2025_2026.png          actual v average-defense wins, 2025 and 2026 only
# 2. dallas_games_2025_2026.png    every game: win chance with an average defense, and the result
# 3. great_offense_bad_defense_all.png  all 88 top-8-offense team-seasons ranked
# 4. parsons_adjusted_top20.png    top 20 defender stints, adjusted for sample size
# 5. parsons_pressure.png          pressure rate on v off, each season, Dallas and Green Bay
# 6. parsons_heavy_lifting.png     Dallas 2021-24 with him on, off, and the league
# 7. player_leaderboard.png        top 25 non-QB players by wins added per season

source(file.path("R", "analysis_helpers.R"))
dal <- fread(file.path(OUT, "dallas_wins.csv"))
games <- fread(file.path(OUT, "dallas_games.csv"))
gobd <- fread(file.path(OUT, "great_offense_bad_defense.csv"))
bys <- fread(file.path(OUT, "parsons_onoff_by_season.csv"))
hl <- fread(file.path(OUT, "parsons_heavy_lifting.csv"))
lb <- fread(file.path(OUT, "player_leaderboard.csv"))
PARSONS <- "00-0036932"

# ---- 1. 2025 and 2026 ------------------------------------------------------------------------
d <- dal[season %in% FOCUS]
dl <- rbind(d[, .(season, games, one_in, series = "With a league-average defense", wins = offense_wins)],
            d[, .(season, games, one_in, series = "Actual", wins = wins)])
dl[, series := factor(series, c("With a league-average defense", "Actual"))]
dl[, panel := factor(sprintf("%d: %d games%s\n%.1f wins lost, about 1 in %d", season, games,
                             fifelse(season == 2026, " (through week 12)", ""),
                             d$offense_wins[match(season, d$season)] - d$wins[match(season, d$season)], one_in))]
p1 <- ggplot(dl, aes(series, wins, fill = series)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%.1f", wins)), vjust = -0.4, size = 4, colour = COL_TEXT) +
  facet_wrap(~panel) +
  scale_fill_manual(values = c(COL_ALT, COL_FOCUS), guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Same offense, average defense: about 3 more wins in 2025 and 3.6 more already in 2026",
       subtitle = "Dallas regular-season wins. 'About 1 in X' = how often an average defense with this offense would win this few.",
       x = NULL, y = "Wins") +
  theme_proj() + theme(panel.grid.major.x = element_blank(), plot.title.position = "plot",
                       strip.text = element_text(size = 10, face = "bold"))
ggsave(file.path(OUT, "dallas_2025_2026.png"), p1, width = 9, height = 5, dpi = 150)

# ---- 2. Game by game -------------------------------------------------------------------------
games[, result := fcase(win == 1, "Won", win == 0.5, "Tied", default = "Lost")]
games[, lab := sprintf("Wk %d %s\n%d-%d", week, opp, pf, pa)]
games[, lab := factor(lab, unique(lab))]
p2 <- ggplot(games, aes(lab, p_offense, fill = result)) +
  geom_col(width = 0.75) +
  geom_hline(yintercept = 0.5, colour = "#bdbdbd", linewidth = 0.3, linetype = "22") +
  facet_wrap(~season, scales = "free_x", ncol = 1, labeller = labeller(season = function(s) paste(s, "season"))) +
  scale_fill_manual(values = c(Won = COL_FOCUS, Lost = COL_LEAGUE, Tied = COL_ALT), name = "Actual result") +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, 1)) +
  labs(title = "Games an average defense would probably have won, Dallas lost",
       subtitle = "Bar = Dallas's chance of winning with its own offense and special teams but a league-average defense. Colour = what actually happened.",
       x = NULL, y = "Win chance with an average defense") +
  theme_proj() + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = 7),
                       plot.title.position = "plot")
ggsave(file.path(OUT, "dallas_games_2025_2026.png"), p2, width = 12, height = 7.5, dpi = 150)

# ---- 3. All 88 -------------------------------------------------------------------------------
g <- copy(gobd)
g[, lab := sprintf("%d. %d %s (off %s, def %s)", rank_among_top8_offenses, season, team, ordinal(off_rank), ordinal(def_rank))]
g[, lab := factor(lab, rev(lab))]
g[, hl := fifelse(team == "DAL" & season %in% FOCUS, "Dallas 2025-26", fifelse(team == "DAL", "Dallas, other seasons", "Other teams"))]
p3 <- ggplot(g, aes(gap_per17, lab, fill = hl)) +
  geom_col(width = 0.75) +
  geom_vline(xintercept = 0, colour = "#bdbdbd", linewidth = 0.3) +
  scale_fill_manual(values = c(`Dallas 2025-26` = COL_FOCUS, `Dallas, other seasons` = "#84b9f3", `Other teams` = COL_LEAGUE), name = NULL) +
  labs(title = "Every top-8 offense since 2016, ranked by wins lost to its defense",
       subtitle = "Wins with a league-average defense minus actual wins, per 17 games. Negative = the defense won games for them.\n2026 through week 12, scaled to 17 games.",
       x = "Wins lost to the defense, per 17 games", y = NULL) +
  theme_proj() + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 6.5),
                       plot.title.position = "plot")
ggsave(file.path(OUT, "great_offense_bad_defense_all.png"), p3, width = 9, height = 15, dpi = 150)

# ---- 4. Parsons adjusted, top 20 defenders ---------------------------------------------------
dfn <- lb[side == "Defense"][order(-epa_better)][1:20]
dfn[, lab := sprintf("%s (%s, %s)", name, team, seasons_lab)]
dfn[, lab := factor(lab, rev(lab))]
dfn[, is_p := pid == PARSONS]
p4 <- ggplot(dfn, aes(y = lab)) +
  geom_col(aes(x = epa_better, fill = is_p), width = 0.7) +
  geom_text(aes(x = epa_better, label = sprintf("%.3f", epa_better)), hjust = -0.15, size = 3, colour = COL_TEXT) +
  scale_fill_manual(values = c(`TRUE` = COL_FOCUS, `FALSE` = COL_LEAGUE), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Adjusted for sample size, Parsons is a top-10 defender on the field-v-bench test",
       subtitle = sprintf("EPA per play the defense saved with him on, beyond a typical starter's on/off gap. Top 20 of %d defender stints, 2016-2025.\nPlayers with many snaps off the field are trusted more, so long-career starters with heavy rotation rise.",
                          lb[side == "Defense", .N]),
       x = "EPA per play saved v a typical starter (adjusted for sample size)", y = NULL,
       caption = "Same-game on/off from nflverse participation, competitive snaps, situation controlled. Stint = one player with one team.") +
  theme_proj() + theme(panel.grid.major.y = element_blank(), plot.title.position = "plot")
ggsave(file.path(OUT, "parsons_adjusted_top20.png"), p4, width = 10, height = 6.5, dpi = 150)

# ---- 5. Pressure travelled -------------------------------------------------------------------
pr <- melt(bys[, .(lab = sprintf("%s\n%d", fifelse(stint == "Green Bay 2025", "Green Bay", "Dallas"), season),
                   `Parsons on the field` = pressure_on, `Parsons off the field` = pressure_off)],
           id.vars = "lab", variable.name = "series", value.name = "rate")
pr[, lab := factor(lab, unique(lab))]
p5 <- ggplot(pr, aes(lab, rate, fill = series)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = fmt_pct(rate)), position = position_dodge(width = 0.75), vjust = -0.4, size = 3.2, colour = COL_TEXT) +
  scale_fill_manual(values = c(COL_FOCUS, COL_ALT), name = NULL) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), expand = expansion(mult = c(0, 0.12))) +
  labs(title = "The pass rush travelled: quarterbacks were pressured more with Parsons on, in both teams",
       subtitle = "Pressure rate on dropbacks, competitive snaps in games he played. Same game, same opponent, him on v off.",
       x = NULL, y = "Pressure rate",
       caption = "NGS pressure from nflverse participation. The provider changed in 2023, so compare on v off within a season, not across seasons.\n2022 is the one season the gap went the other way.") +
  theme_proj() + theme(panel.grid.major.x = element_blank(), plot.title.position = "plot")
ggsave(file.path(OUT, "parsons_pressure.png"), p5, width = 10, height = 5, dpi = 150)

# ---- 6. Heavy lifting ------------------------------------------------------------------------
h <- melt(hl[, .(season, `With Parsons on the field` = with_him_on, `With Parsons off the field` = with_him_off,
                 `League average` = league)], id.vars = "season", variable.name = "series", value.name = "epa")
rk <- hl[, .(season, txt = sprintf("Rank: %s actual\n%s without his\nadjusted share", ordinal(rank_actual), ordinal(rank_without_adjusted)))]
p6 <- ggplot(h, aes(factor(season), epa, colour = series)) +
  geom_hline(yintercept = 0, colour = "#e0e0e0") +
  geom_point(size = 4) +
  geom_text(data = rk, aes(factor(season), y = max(h$epa) + 0.06, label = txt), inherit.aes = FALSE,
            size = 3, colour = COL_TEXT, lineheight = 0.9) +
  scale_colour_manual(values = c(COL_FOCUS, COL_ALT, COL_LEAGUE), name = NULL) +
  scale_y_continuous(limits = c(min(h$epa) - 0.02, max(h$epa) + 0.1)) +
  labs(title = "In 2024 even Parsons couldn't hold up the rest of the defense",
       subtitle = "Dallas EPA allowed per play (lower is better), competitive snaps. 2021-23 the unit was good with or without him; in 2024 it was\nbelow average even with him on. Ranks among 32 teams; 'without his adjusted share' removes his sample-size-adjusted effect.",
       x = NULL, y = "EPA allowed per play") +
  theme_proj() + theme(plot.title.position = "plot")
ggsave(file.path(OUT, "parsons_heavy_lifting.png"), p6, width = 10, height = 5.5, dpi = 150)

# ---- 7. Non-QB leaderboard -------------------------------------------------------------------
top <- lb[1:25]
top[, lab := sprintf("%d. %s, %s (%s, %s)", rank, name, position, team, seasons_lab)]
top[, lab := factor(lab, rev(lab))]
top[, grp := fifelse(pid == PARSONS, "Parsons", side)]
p7 <- ggplot(top, aes(wins_per_season, lab, fill = grp)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.2f", wins_per_season)), hjust = -0.15, size = 3, colour = COL_TEXT) +
  scale_fill_manual(values = c(Parsons = COL_FOCUS, Offense = COL_ALT, Defense = COL_LEAGUE), name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Non-quarterback leaderboard: wins a season added over a typical starter",
       subtitle = sprintf("Same-game on/off, adjusted for sample size, 2016-2025. %d offense and %d defense stints qualify (1,500+ snaps on, 200+ off).\nNo non-QB is reliably worth more than about half a win a season by this test.",
                          lb[side == "Offense", .N], lb[side == "Defense", .N], lb[side == "Offense"][1]$name,
                          ordinal(lb[side == "Offense"][1]$rank), lb[side == "Offense"][1]$wins_per_season),
       x = "Wins per season over a typical starter", y = NULL,
       caption = "Wins = EPA per play better than a typical starter x snaps per season / 35 points per win. On/off compares a player with his backups, so\nplayers who rarely come off (most offensive linemen) cannot qualify.") +
  theme_proj() + theme(panel.grid.major.y = element_blank(), plot.title.position = "plot")
ggsave(file.path(OUT, "player_leaderboard.png"), p7, width = 10.5, height = 7.5, dpi = 150)
cat("extra charts done\n")

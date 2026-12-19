# Cowboys defense: how many wins has it cost, and what was Micah Parsons worth?

[![tests](https://github.com/je-star14/cowboys-defense/actions/workflows/tests.yml/badge.svg)](https://github.com/je-star14/cowboys-defense/actions/workflows/tests.yml)

**Questions:**
1. Dallas has had a top-8 offense in 2025 and 2026, so how many wins has the defense cost them?
2. What was Micah Parsons' effect while in Dallas (2021-2024), and did it travel with him to Green Bay?

**Who would use it:** the Cowboys' front office deciding where the next dollar goes (offense or defense), and anyone arguing about whether trading Parsons explains the collapse.

**Status:** analysis complete for data through 2026 week 12 (regular season only). The feature tests run on every push (GitHub Actions).

## Answer first

### 1. The defense has cost Dallas about 3 wins a season

1. **2025: 7.5 wins, about 10.7 with an average defense.** The offense was 6th in EPA per play and 7th in points; the defense was 32nd. Same offense, same special teams, league-average defense: about **3.2 more wins**.
2. **2026 so far: 5 wins from 12 games, about 8.6 with an average defense.** The offense is 4th in EPA per play and 1st in points per game; the defense is 31st (32nd once you allow for the offenses it has faced). That is **3.6 wins lost in 12 games**, or about 5 over a full season.
3. **This is not bad luck.** With an average defense and this offense, Dallas would have won 7.5 or fewer in 2025 about **1 time in 33**, and 5 or fewer in 12 games in 2026 about **1 time in 90**. A model that also knows how the Dallas defense actually played expects 6.7 wins in 2025 and 5.0 in 2026, right where they are. The gap is the defense.
4. **Among great offenses since 2016, nobody has been let down more.** Of the 88 team-seasons with a top-8 offense, **2026 Dallas ranks 1st and 2025 Dallas 3rd** for wins lost to the defense (per 17 games). 2016 New Orleans is between them. Across all 352 team-seasons, 2026 Dallas is 2nd (behind 2020 Houston) and 2025 Dallas is 25th.
5. **A simple points check agrees.** Swapping Dallas's points allowed for the league average in a Pythagorean formula gives 10.7 wins in 2025 and 8.5 in 2026, almost identical to the play-by-play model.

![Expected v actual Dallas wins](outputs/dallas_expected_v_actual.png)

![Great offense, bad defense](outputs/great_offense_bad_defense.png)

### 2. Parsons: a real pass-rush effect, but not a 4-win player, and not the whole story

1. **The raw on/off split is enormous.** In Dallas 2021-24, in games he played and with the game still competitive, offenses averaged -0.06 EPA per play with Parsons on the field and +0.11 with him off. Controlling for down, distance, field position, score, clock and the snap number within the drive, the same-game gap is **-0.19 EPA per play**. That is the biggest gap of any of 490 defender stints since 2016.
2. **But on/off gaps for single defenders are mostly noise.** A player's gap in his odd-numbered games barely predicts his gap in his even-numbered games (correlation 0.06). So the honest figure has to be **adjusted for sample size**: with about 470 snaps off the field, most of a raw gap is luck, and the adjusted figure pulls it back towards what a typical starter shows. After that he is **7th of 490** stints, worth about **0.017 EPA per play more than a typical starter**, or roughly **13 points and 0.4 wins a season**. That is a cautious floor, not a ceiling: his gap was big in both halves of his games (-0.21 and -0.15), and no other defender of 490 cleared -0.15 in both.
3. **The pass rush is the clearest part, and it travelled.** Quarterbacks were pressured on 35% of dropbacks with him on in Dallas against 28% with him off, and 31% against 24% in Green Bay in 2025. In both teams, the pressure gap was positive in 98-100% of game resamples, and it is the one effect that showed up as strongly after the move.
4. **The team-level story is messier than "Dallas traded him and collapsed".** Dallas were 3rd, 2nd and 4th in defensive EPA per play from 2021 to 2023. In **2024, with Parsons still there** (he missed four games), they fell to 30th, and in 2025-26 they are 32nd and 31st. Green Bay went the other way from what you would expect: 5th in 2024 without him, **21st in 2025** with him, 11th so far in 2026. So most of the Dallas collapse started before he left, and Green Bay did not get a matching jump.
5. **Plain-language version:** Parsons made quarterbacks' lives much harder wherever he played, and Dallas allowed far less with him on the field. But the numbers that look like "he was worth four wins on his own" do not survive a fair check. A sensible estimate is around half a win a season over a good starter, more if you trust his unusually consistent split. Dallas's defense was already broken in 2024; losing him made a bad unit worse rather than turning a good one bad.

![Parsons on and off](outputs/parsons_onoff.png)

![Parsons against every defender](outputs/parsons_league_gaps.png)

![Dallas and Green Bay defense by season](outputs/defense_by_season.png)

### What "adjusted for sample size" means here
The typical starter looks slightly better on the field than off, partly because backups come in late in long drives, when the defense is tired and already losing. Comparing Parsons with 490 other defenders measured exactly the same way cancels that shared bias. Then, because one player's gap in half his games barely predicts the other half, the adjustment treats most of any single gap as luck and pulls it towards the typical starter's gap, harder the fewer off-field snaps there are. It is the same idea as not crowning a hitter after one hot week. Parsons still finishes 7th of 490, so the adjustment shrinks his size, not his ranking.

### Close-ups: 2025 and 2026, game by game, and all 88 great offenses

![2025 and 2026](outputs/dallas_2025_2026.png)

Game by game, Dallas lost games an average defense would usually have won: in 2026, San Francisco (40-46, about a 96% win chance with an average defense), New York (70%), Baltimore (78%), Arizona (63%) and Philadelphia in week 12 (72%). In 2025: Carolina (64%), Minnesota, the Chargers and Detroit (50-58%), and the 40-40 tie in Green Bay (about 100%).

![Every game, 2025 and 2026](outputs/dallas_games_2025_2026.png)

The full ranking of all 88 top-8 offenses is in `outputs/great_offense_bad_defense_all.png` and `outputs/great_offense_bad_defense.csv`.

### How much heavy lifting was Parsons doing?

This looks like a contradiction: Parsons was among the best defenders in the league, yet Dallas were 30th in 2024. It isn't one. One player on about 800 snaps, 0.017 EPA per play better than a typical starter, is worth about 12-15 points a season. Dallas in 2024 were about **57 points worse than an average defense** on competitive snaps. So his adjusted effect covered about **a fifth of the hole**; the other ten players dug the rest.

| Dallas | EPA allowed per play, team | With him on (raw) | League | Rank | Rank without his adjusted share |
|---|---|---|---|---|---|
| 2021 | -0.064 | -0.114 | +0.025 | 2nd | 3rd |
| 2022 | -0.036 | -0.068 | +0.008 | 7th | 8th |
| 2023 | -0.036 | -0.064 | -0.006 | 7th | 12th |
| 2024 | +0.078 | +0.048 | +0.024 | 28th | 29th |

(Competitive snaps only, so ranks differ slightly from the full-season ranks above.) In 2024, **even with Parsons on the field, Dallas were below average** (24th on those snaps alone). Removing his adjusted share costs Dallas only one place in 2021, 2022 and 2024, and five places in 2023. He was a big part of a good unit, but no single defender can lift a unit that is bad around him.

**About the 1.5 wins.** That number is how much worse the whole Dallas defense got from 2024 to 2025-26. It is an upper bound for Parsons, because the same change also includes new coaches, other departures and other players getting worse. His own estimate is the 0.4 wins a season above. The truth is probably in between, closer to 0.4 than 1.5 if you trust the on/off test, and closer to 1.5 if you think his consistent split means the adjustment is too cautious.

![Heavy lifting](outputs/parsons_heavy_lifting.png)

![Pressure travelled](outputs/parsons_pressure.png)

The pressure gap held in four of five seasons (32% v 20% in 2021, 33% v 24% in 2023, 39% v 22% in 2024, 31% v 24% in Green Bay 2025). 2022 was the exception (35% v 40%).

### Non-quarterback leaderboard: who moves wins?

The same method (same-game on/off, situation controlled, adjusted for sample size) applied to every non-QB with 1,500+ snaps on and 200+ off with one team, offense and defense, 2016-2025. Wins per season = EPA per play better than a typical starter, times snaps per season, divided by 35 points per win.

1. **CeeDee Lamb (0.32 wins a season), Kenny Clark (0.29, Green Bay) and Micah Parsons (0.28, Dallas) lead 782 players (828 player-team stints).** The order is too close to call.
2. **11 of the top 25 play offense**, led by Lamb, Tyreek Hill, Mark Andrews, Mike Evans and Julio Jones. The defenders are mostly pass rushers and interior linemen.
3. **The top three hold up; the sizes don't.** Across seven versions (different snap cutoffs, half and double the true-effect variance) Lamb, Clark and Parsons are always in the top 4, and 5 to 12 of the top 25 play offense. The leader's value ranges from 0.15 to 0.87 wins, so read the ranking, not the exact wins (`outputs/leaderboard_sensitivity.csv`).

![Corrected non-QB leaderboard](outputs/player_leaderboard_corrected.png)

#### Correction: why the first version was all defenders

The first version (`R/07_player_leaderboard.R`, [original chart](outputs/player_leaderboard.png)) had 25 defenders in the top 25 and Lamb 60th. Feedback that all-in-one models can skew heavily towards defense before they are tuned prompted a check, and it was right. The original script is unchanged; `R/09_leaderboard_correction.R` has the check and the fix.

- **What went wrong:** every player's gap is pulled towards the average, because small samples are noisy. The strength of that pull was estimated separately for offense and defense, and offense was pulled in much harder.
- **Why it wasn't justified:** the odd v even game correlations behind the two strengths were both close to zero (0.06 for defense, 0.01 for offense), too small and too similar to justify treating the two sides differently.
- **The fix:** one shared strength for both sides.

| | Defense | Offense |
|---|---|---|
| Spread of raw gaps (SD, EPA per play) | 0.046 | 0.046 |
| Odd v even game correlation | 0.06 | 0.01 |
| Spread after the original adjustment | 0.0060 | 0.0019 |
| Spread after the corrected adjustment | 0.0045 | 0.0046 |
| Players in the top 25, original | 25 | 0 |
| Players in the top 25, corrected | 14 | 11 |

The Parsons figure of about 0.4 wins earlier in this README comes from the defenders-only comparison, which uses the defenders' own adjustment.

![Top 20 defenders, adjusted](outputs/parsons_adjusted_top20.png)

Full table: `outputs/player_leaderboard_corrected.csv`. Limits: on/off compares a player with his own backups, so a star with a poor backup looks better than one with a good backup. Players who almost never come off (most offensive linemen, many safeties) cannot qualify. A joint model of every player at once (ridge-regression plus-minus) is the next step; it is now done, below.

### Every player in one model: ridge-regression plus-minus

On/off measures a player against whoever replaced him. `R/10_ridge_plus_minus.R` instead explains every competitive snap's EPA with all 22 players on the field at once (plus the situation and season), so each backup gets his own rating from every snap he played and nobody is measured against his own backup. 277,127 snaps, 10,952 player-team stints in the model (quarterbacks included as controls, left off the leaderboard). The leaderboard keeps every non-QB stint with 1,500+ snaps (1,214), with no off-field minimum, so offensive linemen now qualify.

- **How hard each player is pulled towards typical** is set by 5-fold cross-validation with whole games held out: about 5,000 snaps, one strength shared by offense and defense.
- **Pulled towards what?** Plain ridge pulls everyone towards the league-average player, which flatters a starter whose backup is poor. Pulling each player towards what is typical for his position group and playing time predicted held-out games better (error 1.31389 v 1.31457; situation only 1.31869), so that version is used. The pull is fitted on training games only inside the cross-validation.
- **Ratings repeat far better.** Fitted separately on odd and even games, the same players' ratings correlate 0.55 (0.44 for plain ridge), against 0.06 (defense) and 0.01 (offense) for on/off.

1. **Tyreek Hill (0.63 wins a season), Harrison Smith (0.61), Davante Adams (0.60) and Travis Kelce (0.59) lead; Myles Garrett and Micah Parsons are tied at 0.52 (6th and 7th).** The top few are too close to separate.
2. **15 of the top 25 play offense**, including tackles Ryan Ramczyk (5th) and Lane Johnson (8th), who on/off could barely rate.
3. **Kenny Clark falls from 2nd to 45th (0.31) and CeeDee Lamb from 1st to 38th (0.33).** On the players both methods rate, the two rankings correlate 0.55.

![Ridge non-QB leaderboard](outputs/player_leaderboard_ridge.png)

**Why Clark falls.** Green Bay allowed 0.073 EPA a play less with Clark on the field than off. The ridge ratings split that gap: about 30% Clark himself, 5% his backups being below average, 12% other good defenders on the field with him, 10% weaker offenses faced, and 42% situation and luck. On/off gave him all of it. Parsons is the other way round: only 467 off-field snaps, so on/off pulled him in hard, while ridge uses all 2,555 of his snaps (`outputs/onoff_gap_split_ridge.csv`, `outputs/backups_ridge.csv`).

**Tested and not used: a pull based on each player's own stats.** `R/11_ridge_stats_prior.R` adds credited stats per snap to the pull (sacks, QB hits, tackles for loss, passes defensed, interceptions and forced fumbles; targets, receiving EPA, carries and rushing EPA), the usual way to separate players who are always on the field together. On the same held-out games it did no better (1.31389 v 1.31389) and repeated slightly worse (0.54 v 0.55), largely because receiving and rushing EPA are already part of the EPA being predicted. It mainly pushed receivers up, so the position-and-playing-time version stays.

Limits: players who are almost always on the field together share credit evenly; players with short stints (for example Prince Amukamara, 10th on 2,081 snaps) are the least certain; the 5,000-snap strength was chosen with all games, and the position pull is shared by both halves, which flatters the odd v even figure slightly. Full table: `outputs/player_leaderboard_ridge.csv`.

## Data

| Source | Grain | Used for | Notes |
|---|---|---|---|
| nflverse play-by-play (`nflreadr::load_pbp`) | play | EPA, success, sacks, hits, scores, game state | 2016-2026 week 12, regular season. 2,818 games |
| nflverse participation (`nflreadr::load_participation`) | play | defenders on the field, NGS pressure | 2016-2025. No 2026 file yet, so Green Bay 2026 is team-level only |
| nflverse players (`nflreadr::load_players`) | player | names and positions | Parsons is `00-0036932` |

Available: who was on the field for every defensive snap through 2025, and EPA for every play. So on/off is measured directly, within the same game. Not available: who was responsible within a play, or 2026 participation. Pressure comes from two providers (before and after 2023), so pressure rates are compared on v off within a season, never across eras.

**Definitions**

| Feature | Definition | Why |
|---|---|---|
| Offense EPA | Sum of EPA on the team's passes and runs (no kneels, spikes, two-point tries or no-plays) | How many points the offense added |
| Defense EPA allowed | Same, for the opponent's offense (higher = worse defense) | Points the defense gave up, allowing for field position |
| Special-teams EPA | EPA on kicks and punts from the team's side (`special_teams_play` is missing on some kicks, so `play_type` is checked too) | Kept at actual in the counterfactual |
| Wins with an average defense | Each game re-run with the team's offense and special teams and every game-by-game performance of a league-average defense that season | The headline counterfactual |
| Competitive snap | Offense win probability 5-95% | Drops garbage time |
| Same-game on/off | EPA on snaps with him on minus snaps with him off, within each game he played | Opponent, weather, game plan and injuries to others are the same on both sides |
| Typical starter's gap | Average same-game gap across 490 defender stints (1,500+ on, 200+ off) | The bias every player shares |

## Detail

### Question 1: the team-game win model (`R/02_win_model.R`)

**Why this approach.** Three were considered. A points-based Pythagorean model is simple but blames the defense for points given up after offensive turnovers on short fields. A win-probability model from offensive points has the same problem. A team-game model of win against offense EPA, defense EPA allowed and special-teams EPA separates the units, because EPA already allows for where each drive started. It is used for the headline, with Pythagorean as a cross-check.

**Re-running against an average defense.** Plugging in one fixed "average" EPA value would give the average defense the same game every week and overstate how certain the result is. Instead, each Dallas game is scored against every game an average defense played that season (each team-game's EPA allowed, with that team's season average removed and the league average added back), and the win chances are averaged. The fixed-value version gives 11.7 and 9.6 wins (slightly higher) and is kept in `team_season_wins.csv` as `offense_wins_fixed`.

| Dallas | Games | Actual wins | Model with actual defense | With an average defense | Wins lost | Offense rank | Defense rank | Chance an average defense does this badly |
|---|---|---|---|---|---|---|---|---|
| 2025 | 17 | 7.5 | 6.7 | 10.7 | 3.2 | 6th | 32nd | about 1 in 33 |
| 2026 | 12 | 5.0 | 5.0 | 8.6 | 3.6 | 4th | 31st | about 1 in 90 |
| 2021-23 avg | 17 | 12.0 | 12.1 | 10.8 | -1.2 | | 2nd-4th | |

In 2021-23 the defense was worth about one extra win a year; since 2025 it has cost about three.

**Model comparison (leave-one-season-out, 2016-2026, ties left out):**

| Model | Log loss | Brier | Accuracy | Pros | Cons | When to choose |
|---|---|---|---|---|---|---|
| Logistic regression | **0.117** | **0.035** | **95.2%** | Smooth, calibrated, coefficients readable (1 EPA of offense = 1 EPA of defense by symmetry) | Assumes a straight-line effect on the log-odds scale | Few strong, roughly linear inputs, as here |
| LightGBM | 0.153 | 0.044 | 94.4% | Fast, finds interactions | Flat steps when one input is swapped, so poor for counterfactuals | Many inputs, non-linear effects |
| Random forest | 0.158 | 0.047 | 93.9% | Little tuning, robust | Probabilities squashed towards 0.5 at the extremes | Noisy inputs, quick baseline |
| XGBoost | 0.160 | 0.046 | 94.1% | Strong general learner | Same step problem; needs tuning | Large tabular problems |
| Home field only | 0.690 | 0.248 | 54.4% | Baseline | Knows nothing about the game | Floor to beat |

With only four inputs that act almost linearly (net EPA nearly decides a game), the trees add noise and no signal. Calibration is close across the range (`outputs/win_model_calibration.png`). Every game appears twice (once per team), so the fit is symmetric by construction; its standard errors are not used.

**Pythagorean cross-check** (`pythag_check.csv`, exponent 2.88 fitted to 2016-2026): with Dallas's actual points for and the league-average points against, 10.7 wins in 2025 and 8.5 in 2026. That this agrees with the EPA model says the result does not depend on the method.

**Points per win:** 35 points of season point differential per win (2016-2025, fitted), used to turn Parsons' EPA into wins.

### Question 2: Parsons on and off (`R/03_parsons_onoff.R`, `R/04_league_onoff.R`, `R/05_parsons_points.R`)

**Snaps.** Dallas defensive snaps 2021-24: 3,160 with him on, 713 off in games he played, 306 in games he missed (2021: one game; 2024: four). Green Bay 2025: 664 on, 191 off in games he played, 197 in three games missed.

**How the off-field problem is handled, step by step (EPA per play, on minus off, Dallas 2021-24):**

| Version | Gap |
|---|---|
| 1. Raw, every snap | -0.135 |
| 2. Situation and opponent offense controlled, every snap (includes games he missed) | -0.116 |
| 3. Same game only, games he played, situation controlled | -0.141 |
| 4. As 3, competitive snaps only (main raw model) | -0.187 |
| 5. As 4, minus the typical starter's gap | -0.180 |
| 6. As 5, adjusted for sample size (headline) | **-0.017** |

Situation = down, log distance, field-position band, score margin, quarter, win probability, last two minutes of the half, and snap number within the drive. The drive snap number matters: rotation snaps come late in long drives, when the defense is already losing. Same-game comparison handles opponent quality, injury games and rest weeks. Competitive snaps remove garbage time.

**Other outcomes (version 4):**

| Outcome | Dallas 2021-24 on | Off | Same-game gap | Green Bay 2025 on | Off | Same-game gap |
|---|---|---|---|---|---|---|
| EPA allowed per play | -0.06 | +0.11 | -0.19 | +0.01 | +0.08 | -0.07 |
| Offense success rate | 43% | 49% | -3.8 pts | 44% | 47% | +1.5 pts |
| Pressure rate (dropbacks) | 35% | 28% | +5.9 pts | 31% | 24% | +12.4 pts |
| Sack or QB hit rate | 17% | 13% | +3.1 pts | 17% | 10% | +7.7 pts |
| Points per drive (75%+ on v 25% or less, raw) | 1.6 | 2.0 | | 1.8 | 3.0 | |

By season in Dallas, the same-game EPA gap was -0.20, -0.19 and -0.30 in 2021-23, then about 0 in 2024 (`parsons_onoff_by_season.csv`). Single seasons are too noisy to rank: one season's gap tells you nothing about the next (split-half correlation about 0), so the season-level adjusted figures are all pulled to the average.

**Points and wins per season (`parsons_value.csv`, 35 points per win):**

| Measure | EPA per play | Points a season | Wins a season |
|---|---|---|---|
| Raw same-game gap (790 snaps a season) | -0.19 | 148 | 4.2 |
| Adjusted for sample size, v typical starter (headline) | -0.017 | 13 | 0.4 |
| Dallas team change, 2021-24 to 2025-26 | | 175 | 5.0 |
| Dallas team change, 2024 to 2025-26 | | 52 | 1.5 |
| Green Bay team change, 2023-24 to 2025-26 | | -23 | -0.6 |

The raw figure is mostly noise and selection: a defender's on/off gap in his odd-numbered games barely predicts it in his even-numbered games (correlation 0.06), so the sample-size adjustment pulls it most of the way back to the typical starter. A four-win edge rusher would also be far outside anything else in the data. The Dallas team change is an outer bound: it also includes coaching changes, other departures and the 2024 slide that happened with him on the roster. The 2024 to 2025-26 change (1.5 wins) is the cleanest team-level "before and after" and sits above the cautious on/off figure. Green Bay's change runs the wrong way for a big Parsons effect, though their 2026 rebound (11th) comes without participation data to check who was on the field.

## Limitations
- **On/off is not a full player model.** It compares Parsons with whoever replaced him. For the league leaderboard this is now handled by ridge-regression plus-minus (`R/10_ridge_plus_minus.R`). The Dallas questions keep on/off, because "what did Dallas lose without him" includes the backups who replaced him.
- **2026 has no participation data**, so Green Bay 2026 is team-level only, and the 2026 Dallas season is 12 games.
- **EPA is not opponent-adjusted inside the win model.** The defense ranks adjusted for offenses faced are reported alongside and tell the same story (Dallas 32nd in both 2025 and 2026).
- **The win model treats games as independent** and uses actual offensive EPA. Some of a bad defense's cost may show up in the offense (more possessions, chasing games), which this model gives to the offense.
- **Pressure** changes provider in 2023, so only within-season on/off comparisons are made.
- **Regular season only.** Neutral-site games are coded as home games for the listed home team.

## How to run
```
Rscript -e "renv::restore()"
Rscript R/run_all.R
```
From the project folder. `renv::restore()` installs the exact package versions recorded in `renv.lock` (R 4.6.1), once. `run_all.R` downloads data on first run (a few minutes), then runs every script and the 58 `testthat` checks (about 5 minutes after the download). Outputs go to `outputs/`, and `outputs/run_log.txt` has the full log.

**Settings** live in `config.yml`: seasons, the Parsons player id and Dallas seasons, the competitive win-probability range, the snap thresholds for a stint, the random seed and the data and output folders. `R/config.R` reads it and every script gets its settings from there, so a new week or a different threshold is a one-line change in one file. `tests/testthat/test-config.R` checks that the file loads and its values make sense.

| Script | Does |
|---|---|
| `config.yml` | Every setting the pipeline uses |
| `R/config.R` | Reads `config.yml` into the constants the scripts use |
| `R/fetch_data.R` | Downloads play-by-play, participation and players |
| `R/features.R` | Pure feature functions (tested in `tests/testthat/test-features.R`) |
| `R/models.R` | On/off model helpers |
| `R/01_build.R` | Team-game and play tables |
| `R/02_win_model.R` | Win model, comparison, counterfactual, rankings, Pythagorean check |
| `R/03_parsons_onoff.R` | Parsons on/off, every model version |
| `R/04_league_onoff.R` | Every defender's on/off and the sample-size adjustment |
| `R/05_parsons_points.R` | Team before/after, points and wins per season, heavy-lifting table |
| `R/06_charts.R` | Charts |
| `R/07_player_leaderboard.R` | Non-QB on/off leaderboard, offense and defense (first version) |
| `R/08_extra_charts.R` | Close-up, heavy-lifting, pressure and leaderboard charts |
| `R/09_leaderboard_correction.R` | Corrected leaderboard, the evidence for the fix, and the sensitivity re-runs |
| `R/10_ridge_plus_minus.R` | Ridge-regression plus-minus leaderboard, cross-validation, odd v even check, Clark and Parsons gap split (about 20 minutes) |
| `R/11_ridge_stats_prior.R` | Tests a stats-based pull against the position pull (downloads credited stats on first run; about 20 minutes) |

**Not done yet:** the Vercel dashboard.

## Licence

Code: MIT (see `LICENSE`). Data: nflverse (nflfastR play-by-play, NGS participation, players).

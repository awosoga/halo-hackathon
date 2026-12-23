# 2027 HALO Hackathon Event Tagging
## Description

The HALO Hackathon 2027 data tells you where every player and the puck were, 30 times a second, in 103 AHL games. It doesn't tell you what happened: there are no passes, shots, zone entries or goals.

**This (mostly vibe-coded) repo adds them.** It turns the tracking files into a table of time-stamped events that joins straight back to the tracking, so you can start on your own question instead of on event detection.

| The HALO data has | This repo adds |
| --- | --- |
| Player, referee and puck positions | Passes, incomplete passes, shots, dump-ins and dump-outs, zone entries, puck recoveries and faceoff wins, each with a team, player, location and frame |
| No official scoring | Shots on goal, goals, penalties and goalie changes from the AHL, matched to tracking frames |
| No shot quality | Expected goals for each unblocked shot |
| No measure of certainty | Where each event came from, how often that type of tag was right in testing, and a flag on events that look wrong |

No HALO data, or anything made from it, is included here. You need your own copy as a registered entrant, and you run the scripts on it yourself.

## Status

**Active:** changes are expected. The whole process has been run on all 103 games.

## What You Get

Everything is written to `derived/`, which git ignores.

| File | One row per | Use it for |
| --- | --- | --- |
| `tagged_events.parquet` | event, tagged and official | Most analysis: **start here** |
| `events.parquet` | official AHL event | Game clock, goalie, power play, shot quality, penalty length |
| `event_tracking.parquet` | person on the ice at each official event | Where everyone was on a shot, goal or penalty |

### Columns in `tagged_events.parquet`

| Column | Meaning |
| --- | --- |
| `game_id`, `period`, `frame_idx` | Keys that join to the HALO `frames` and `tracks` files |
| `ts` | Time of the frame, UTC |
| `event`, `detail` | What happened (see below) |
| `team_side`, `player_id` | Who did it, using the HALO ids |
| `x`, `y` | Where, in HALO coordinates: metres from centre ice, with `y` running end to end |
| `source` | `model`, `rule`, `AHL` (official, no matching tag) or `model + AHL` (official, matched to a tag) |
| `precision` | Share of tags of this type that were right in testing. Empty for official events |
| `suspect` | `TRUE` when the event looks wrong: an official time that doesn't fit the tracking, or a spot off the rink |
| `xg` | Expected goals: the chance the shot scores. Empty for blocked shots and empty nets |

### Events

| `event` | `detail` | When it is logged | `player_id` |
| --- | --- | --- | --- |
| `Play` | Direct, Indirect (off the boards) | A completed pass leaves the stick | Passer |
| `Incomplete Play` | Direct, Indirect | A failed pass leaves the stick | Passer |
| `Shot` | On Net, Blocked, Missed, or empty if unclear | The shot is released | Shooter |
| `Goal` | On Net | The shot is released | Scorer |
| `Dump In/Out` | Retained, Lost | The puck is dumped | Player who dumped it |
| `Zone Entry` | Carried, Dumped, Played (passed in) | The puck crosses the blue line | Last attacker to touch it |
| `Puck Recovery` | | A player gains the puck, including takeaways | Player who gained it |
| `Faceoff Win` | | Play starts | Winning team's player nearest the dot |
| `Penalty Taken` | Type of penalty | Near the whistle | Penalized player |

A goal appears once, as `Goal`, not as a `Shot` too. Event names follow the [Big Data Cup](https://github.com/bigdatacup/Big-Data-Cup-2026).

## Using the Events

These examples are in R, but any tool that reads Parquet will work.

Load the events and turn the rink so that every team attacks toward +y. Teams switch ends each period, so do this before comparing locations:

```r
library(tidyverse)
library(arrow)

data_dir <- "halo-2027-parquet"

directions <- read_parquet(file.path(data_dir, "periods.parquet")) |>
  select(game_id, period, home_attacks_toward, away_attacks_toward)

events <- read_parquet("derived/tagged_events.parquet") |>
  left_join(directions, by = c("game_id", "period")) |>
  mutate(
    toward = if_else(team_side == "home", home_attacks_toward, away_attacks_toward),
    flip = if_else(toward == "y_neg", -1, 1),
    att_x = x * flip,
    att_y = y * flip
  )
```

Find where every player was at each event, here for passes in one game:

```r
game <- events$game_id[1]

passes <- events |>
  filter(game_id == game, event == "Play") |>
  select(game_id, period, frame_idx, passer = player_id, passing_side = team_side)

on_ice <- read_parquet(file.path(data_dir, "tracks", paste0(game, ".parquet"))) |>
  filter(team_side != "referee") |>
  inner_join(passes, by = c("game_id", "period", "frame_idx"))
```

Ask what an event led to, here whether carried entries produce more shots than dumped ones:

```r
shots <- events |>
  filter(event %in% c("Shot", "Goal")) |>
  select(game_id, period, team_side, shot_ts = ts)

events |>
  filter(event == "Zone Entry") |>
  mutate(entry = row_number(), until = ts + 10) |>
  left_join(shots, by = join_by(game_id, period, team_side, ts <= shot_ts, until >= shot_ts)) |>
  summarise(shot = any(!is.na(shot_ts)), .by = c(entry, detail)) |>
  summarise(entries = n(), shot_within_10s = mean(shot), .by = detail)
```

To keep only the more reliable events, filter on `suspect` and `precision`. Keep the empty `precision` values, because those are official:

```r
reliable <- events |> filter(!suspect, is.na(precision) | precision >= 0.6)
```

## How Far to Trust the Tags

The tags are estimates. They were tested on 13 hand-labelled Big Data Cup games, predicting each game from models trained on the others. A tag counts as right if it has the correct type and team and is within 2 seconds and 6 metres of the label. Faceoffs use a fixed rule, so they were scored on the four games not used to tune it.

| Event | Right when tagged | Share of real events found | Suggested use |
| --- | --- | --- | --- |
| Pass (`Play`) | 77% | 62% | Good for team-level analysis |
| Zone entry | 76% | 79% | Good for team-level analysis |
| Shot | 65% | 59% | Good for team-level analysis; official shots are added on top |
| Faceoff win | 67% | 63% | Good for team-level analysis |
| Dump-in or dump-out | 61% | 46% | With caution |
| Puck recovery | 58% | 60% | With caution |
| Incomplete pass | 32% | 37% | Best avoided |

As a second check on 258 NHL goals the models hadn't seen, they tagged the scoring shot on 76% and the pass that set it up on 74%. They also tagged 84% of the 77 other official shot attempts in those clips.

Before you build on them:

- **Compare, don't count.** Many real events are missed, so rates and comparisons between teams are safer than raw totals.
- **These scores come from other leagues' data.** In the AHL games only official shots can be checked. Before the official events were merged in, the models found about two in three of the 5,581 with a trusted time, at the same settings as the table above. No tags have been checked against video.
- **Zone entries may be over-tagged.** There are more per game than in the labelled data. How a zone was entered was right 87% of the time, but `Played` is the weakest type.
- **Shots with `source` = `model` are less certain than their `precision` suggests.** The AHL lists every shot on goal, so these can only be blocked or missed attempts, and the easier shots have already been matched. The model is set to add about as many per game as the NHL records. Whether one was blocked or missed is a rough guess.
- **Expected goals are on an NHL scale.** They use only distance, angle, rebounds and the number of skaters, so they suit comparing shots and teams better than predicting AHL scores.
- **Official shot times are approximate.** The AHL clock is only a guide, and in some periods it drifts because live play is missing from the tracking. That drift is corrected using goals and penalties, then each shot is placed where the shooter, the puck and the official location best agree. Events that still don't fit are marked `suspect`. `frame_match` in `events.parquet` says how well: `close`, `loose` or `clock` (game clock only).

## Running It

You need R and these packages:

```r
install.packages(c(
  "tidyverse", "arrow", "data.table", "stringi",
  "fastRhockey", "nhlscraper", "tidymodels", "xgboost"
))
```

Use `nhlscraper` 0.7.0 or later. Models saved with `xgboost` 1.x don't load in 3.x, so retrain them if you upgrade.

**1. Add the HALO data.** Put the folder in the project root. The scripts expect the full set, `halo-2027-parquet/`. To try the sample first, change `data_dir` at the top of `join_events.R` and `tag_halo.R`.

**2. Add the Big Data Cup data.** The models learn from it. Download every file from the [2025](https://github.com/bigdatacup/Big-Data-Cup-2025/releases/tag/Data) and [2026](https://github.com/bigdatacup/Big-Data-Cup-2026/releases/tag/Data) releases (about 900 MB) into `bdc/2025/` and `bdc/2026/`, keeping the file names.

**3. Run the scripts** from the project root, in this order:

```sh
Rscript join_events.R           # match official AHL events to the tracking
Rscript get_nhl_goals.R 600     # download NHL goals and play-by-play for training (1 GB)
Rscript entry_model.R           # train the zone entry model
Rscript touch_model.R release   # train the pass, shot and dump model
Rscript touch_model.R gain      # train the puck recovery model
Rscript xg_model.R              # train the expected goals model
Rscript tag_halo.R              # tag the games and merge in the official events
```

Once the downloads are done, training takes a few minutes on a laptop, and joining and tagging all 103 games takes about five more. The models are saved, so you only rerun `join_events.R` and `tag_halo.R` if the HALO data changes.

## How It Works

1. **Official events.** `fastRhockey` supplies the AHL play-by-play. Each game is matched to its tracking, the game clock is lined up with stretches of live play and corrected where it drifts, and each shot is moved to the frame where it was most likely released.
2. **Candidate events.** Simple rules on puck speed and the nearest player find every moment someone might have gained or released the puck, or crossed a blue line with it.
3. **Models.** Gradient-boosted trees (`tidymodels`, `xgboost`) decide which candidates are real and what type they are, using player and puck movement before and after. They beat hand-tuned rules overall in all 13 test games. Faceoffs still use a rule, because a model did no better. The pass, shot and dump model also learns from official events in NHL goal replays. That helps on NHL tracking but made no difference on the AHL games, and it didn't improve the other models.
4. **Merge.** Tagged shots are paired with official ones. Where the two disagree, the AHL wins.
5. **Expected goals.** A model trained on two NHL seasons of unblocked shots scores each shot. It ranked official AHL shots about as well as NHL ones (ROC AUC 0.72 and 0.73).

## Future Steps

The main limit is that the models learn from other tracking systems, and the only check available on the AHL games is official shots. More training data hasn't helped so far: neither NHL replays nor the official AHL shots made the models better on AHL tracking. So the next steps are about closing that gap, and each must be judged on the same tests: official AHL shots found at an equal number of tags, plus the Big Data Cup scores.

**Better event detection**

- **Use what only HALO has.** Puck height, player velocity and body orientation aren't in the training data. Height should separate shots and dumps, usually in the air, from passes on the ice. The way in is self-training: tag the AHL games, keep the confident tags, and retrain with these inputs.
- **Adjust for the difference between tracking systems.** Weight the training examples that look most like AHL tracking.
- **Tag whole sequences.** Each touch is judged on its own, so tags can contradict each other. A completed pass should be followed by a teammate's touch, and a failed one by the other team gaining the puck. Choosing the most likely consistent sequence, with a hidden Markov model for example, should help incomplete passes and recoveries most.
- **Label from video.** Correcting a few hundred of the least certain tags would give the first direct accuracy check on AHL tracking, and better training data.
- **Get matching event data.** If detailed event data exists for these games, from Spiideo or another provider, even a few games would allow a proper test.

**New data that doesn't rely on event tags**

These come straight from the tracking, so they are more reliable than any tag:

- **Shift charts:** who was on the ice at every moment. That allows line combinations, ice time, and shots for and against with each player on the ice (Corsi), none of which the AHL publishes.
- **Strength state:** 5-on-4, empty net and so on, read from the tracking and checked against the official penalties.
- **Skating stats:** top speed, bursts and distance for each player, comparable to NHL EDGE.

**Describing play**

Clustering possession sequences could label types of play, such as rushes, cycles and forechecks. This won't make the tags more accurate. Name each cluster by watching examples, and treat the clusters as descriptions, not ground truth.

## Directory Structure

```
.
├── join_events.R               # 1. official AHL events joined to the tracking
├── get_nhl_goals.R             # 2. downloads NHL goal replays and play-by-play for training
├── entry_model.R               # 3. trains and tests the zone entry model
├── touch_model.R               # 4. trains and tests the pass, shot, dump and recovery models
├── xg_model.R                  # 5. trains and tests the expected goals model
├── tag_halo.R                  # 6. tags the HALO games and writes the final table
├── event_rules.R               # data loaders, candidate events and the original rules
├── validate_rules.R            # scoring against Big Data Cup labels
├── validate_nhl.R              # scoring against NHL goals
├── nhl_held_out.txt            # NHL games kept out of training
│
│   # Not in git: you add the first two, and the scripts create the third
├── halo-2027-parquet/          # HALO tracking data
├── bdc/                        # Big Data Cup data, in 2025/ and 2026/
└── derived/                    # event tables, saved models and downloads
```



## Additional Documents

- The HALO data dictionary is the `README.md` inside the HALO data folder.
- The Big Data Cup event definitions are in its [2026 repo](https://github.com/bigdatacup/Big-Data-Cup-2026).

### Data sources and terms

- **HALO tracking data**, by Spiideo, is shared only with registered HALO Hackathon 2027 entrants, for the contest. Don't share, post or resell it. Keep the files in `derived/` private too, since they are built from it.
- **Big Data Cup data**, by Stathletes, is free for non-profit research under its [user agreement](https://github.com/bigdatacup/Big-Data-Cup-2025/blob/main/legal.md).
- **AHL play-by-play** comes through [`fastRhockey`](https://CRAN.R-project.org/package=fastRhockey).
- **NHL goal replays and play-by-play** come from the season files that [`nhlscraper`](https://github.com/RentoSaijo/nhlscraper) hosts on [Hugging Face](https://huggingface.co/datasets/RentoSaijo/NHL_DB). They list no license and were collected from unofficial NHL endpoints, so check the NHL's terms before publishing work that relies on them.

If you use this in a contest entry, list the last three as outside data. The contest allows outside data, but your main analysis must come from the HALO data.

## Maintainers & Contacts

- David Awosoga ([awosoga](https://github.com/awosoga))

If you use this repo in your project, I'd appreciate a shoutout!
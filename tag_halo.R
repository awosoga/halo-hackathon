# Tag events in the HALO/Spiideo tracking data with the touch and zone entry models (faceoffs
# use a rule, which a model couldn't beat), then merge in the official AHL shots, goals and
# penalties, and give each shot its expected goals.
#
# Run join_events.R, entry_model.R, touch_model.R (release, then gain) and xg_model.R first.
# Writes derived/tagged_events.parquet (git-ignored).
# Columns: game_id, period, frame_idx join to tracking; x, y are in tracking coordinates.
source("touch_model.R") # also loads entry_model.R and event_rules.R
source("xg_model.R")
library(arrow)

data_dir <- "halo-2027-parquet"
cores <- 5

entry_model <- readRDS("derived/entry_model.rds")
release_model <- readRDS("derived/release_model.rds")
gain_model <- readRDS("derived/gain_model.rds")
xg_model <- readRDS("derived/xg_model.rds")

# The AHL lists every shot on goal, so the model only has to add misses and blocks. Its usual
# cut-off (0.3) adds about 100 a game, where an NHL game has about 61. This one gives about 61.
release_model$cuts["Shot"] <- 0.6

# Share of tags that were right on Big Data Cup games the model or rule hadn't seen.
tag_precision <- c(
  "Faceoff Win" = 0.67,
  "Zone Entry" = entry_model$precision,
  release_model$precision,
  gain_model$precision
)

load_halo <- function(id) {
  all <- read_parquet(file.path(data_dir, "frames", paste0(id, ".parquet"))) |>
    filter(active_play) |>
    arrange(period, frame_idx)
  frames <- all |>
    transmute(
      frame = row_number(),
      period,
      frame_idx,
      ts,
      t = as.numeric(ts),
      clock = t,
      pu = puck_y,
      pw = puck_x
    ) |>
    mutate(
      seg = cumsum(
        period != lag(period, default = 0L) | t - lag(t, default = 0) > 0.5
      )
    )
  players <- read_parquet(
    file.path(data_dir, "tracks", paste0(id, ".parquet")),
    col_select = c(period, frame_idx, team_side, player_id, role, x, y)
  ) |>
    filter(team_side != "referee") |>
    inner_join(
      select(frames, frame, period, frame_idx),
      by = c("period", "frame_idx")
    ) |>
    transmute(
      frame,
      id = player_id,
      side = team_side,
      goalie = role == "goalkeeper",
      u = y,
      w = x
    )
  build_game(id, frames, players)
}

tag_game <- function(id) {
  g <- load_halo(id)
  entries <- predict_entries(entry_model, entry_candidates(g)) |>
    pick_entries(entry_model$cut) |>
    entry_tags()
  bind_rows(
    tag_events(g) |> filter(event == "Faceoff Win"),
    entries,
    tag_touches(g, release_model, "release"),
    tag_touches(g, gain_model, "gain")
  ) |>
    rename(player_id = id) |>
    left_join(select(g$frames, frame, frame_idx, ts), by = "frame") |>
    transmute(
      game_id = .env$id,
      period,
      frame_idx,
      ts,
      event,
      detail,
      team_side = side,
      player_id,
      x = w,
      y = u
    )
}

ids <- str_remove(list.files(file.path(data_dir, "tracks")), "\\.parquet$")
tags <- parallel::mclapply(
  ids,
  tag_game,
  mc.cores = cores,
  mc.preschedule = FALSE
)
failed <- map_lgl(tags, inherits, "try-error")
if (any(failed)) {
  stop(
    "Tagging failed for ",
    toString(ids[failed]),
    ": ",
    tags[[which(failed)[1]]]
  )
}
tags <- list_rbind(tags) |> mutate(tag = row_number())

# Official AHL events. A goal is listed as a shot too, so keep only the goal row.
official <- read_parquet("derived/events.parquet") |>
  filter(
    event %in% c("shot", "goal", "penalty"),
    !(event == "shot" & stops_play)
  ) |>
  mutate(
    ahl = row_number(),
    event = recode(
      event,
      shot = "Shot",
      goal = "Goal",
      penalty = "Penalty Taken"
    )
  )
missing <- setdiff(ids, official$game_id)
if (length(missing)) {
  stop("Run join_events.R first; no AHL events for ", toString(missing))
}

# Pair each official shot with a tag: same team, close in time (AHL times run late), and the
# same shooter or the same place. If no shot was tagged, the AHL overrules the model: a pass
# or dump by that shooter from that spot was really the shot. Each is used once, best first.
releases <- c("Play", "Incomplete Play", "Dump In/Out")
pairs <- official |>
  filter(event != "Penalty Taken", !suspect) |>
  mutate(from = clock_ts - 6, to = clock_ts + 4) |>
  inner_join(
    tags |>
      filter(event %in% c("Shot", releases)) |>
      select(
        tag,
        tag_event = event,
        game_id,
        period,
        team_side,
        tag_ts = ts,
        tag_player = player_id,
        x,
        y
      ),
    by = join_by(game_id, period, team_side, from <= tag_ts, to >= tag_ts)
  ) |>
  mutate(
    dist = sqrt((x - event_x)^2 + (y - event_y)^2),
    same_player = coalesce(player_id == tag_player, FALSE),
    was_shot = !tag_event %in% releases
  ) |>
  filter(if_else(was_shot, same_player | dist < 6, same_player & dist < 6)) |>
  arrange(desc(was_shot), desc(same_player), dist)
keep <- logical(nrow(pairs))
for (k in seq_len(nrow(pairs))) {
  keep[k] <- !any(
    pairs$ahl[keep] == pairs$ahl[k] | pairs$tag[keep] == pairs$tag[k]
  )
}
found <- sum(pairs$was_shot[keep]) # official shots the model had tagged by itself
pairs <- pairs[keep, ] |>
  select(tag, ahl, ahl_event = event, ahl_player = player_id)

confirmed <- tags |>
  left_join(pairs, by = "tag") |>
  mutate(
    source = case_when(
      !is.na(ahl) ~ "model + AHL",
      event == "Faceoff Win" ~ "rule",
      .default = "model"
    ),
    shot = event == "Shot",
    # The AHL lists every goal and shot on goal, so an unpaired tag is neither.
    detail = case_when(
      !is.na(ahl) ~ "On Net",
      shot & detail == "On Net" ~ NA,
      .default = detail
    ),
    event = coalesce(ahl_event, event),
    player_id = coalesce(ahl_player, player_id),
    precision = if_else(is.na(ahl), unname(tag_precision[event]), NA),
    suspect = abs(x) > 13.5 | abs(y) > 31 # off the rink
  ) |>
  select(-tag, -ahl, -ahl_event, -ahl_player, -shot)

added <- official |>
  filter(!ahl %in% pairs$ahl) |>
  transmute(
    game_id,
    period,
    frame_idx,
    ts,
    event,
    detail = if_else(event == "Penalty Taken", event_type, "On Net"),
    team_side,
    player_id,
    x = event_x,
    y = event_y,
    source = "AHL",
    precision = NA,
    suspect
  )

tagged <- bind_rows(confirmed, added) |> arrange(game_id, ts)
stopifnot(
  "every official event appears once" = sum(str_detect(tagged$source, "AHL")) ==
    nrow(official),
  "every event needs a frame" = !anyNA(tagged$frame_idx)
)

# Expected goals. Not for blocked shots (the model hasn't seen any) or empty nets.
on_ice <- function(id) {
  at <- tagged |>
    filter(game_id == id, event %in% c("Shot", "Goal")) |>
    distinct(period, frame_idx)
  read_parquet(
    file.path(data_dir, "tracks", paste0(id, ".parquet")),
    col_select = c(period, frame_idx, team_side, role)
  ) |>
    inner_join(at, by = c("period", "frame_idx")) |>
    summarise(
      skaters = sum(role == "skater"),
      goalie = any(role == "goalkeeper"),
      .by = c(period, frame_idx, team_side)
    ) |>
    mutate(game_id = id)
}
ice <- par_map(ids, on_ice) |> list_rbind()
directions <- read_parquet(file.path(data_dir, "periods.parquet")) |>
  select(game_id, period, home_attacks_toward)
shots <- tagged |>
  mutate(row = row_number()) |>
  filter(event %in% c("Shot", "Goal")) |>
  mutate(
    rebound = as.numeric(ts - lag(ts), units = "secs") <= 3,
    .by = c(game_id, period, team_side)
  ) |>
  left_join(directions, by = c("game_id", "period")) |>
  mutate(
    flip = if_else((home_attacks_toward == "y_pos") == (team_side == "home"), 1, -1),
    other = if_else(team_side == "home", "away", "home")
  ) |>
  left_join(
    select(ice, -goalie),
    by = c("game_id", "period", "frame_idx", "team_side")
  ) |>
  left_join(
    rename(ice, opponents = skaters),
    by = c("game_id", "period", "frame_idx", "other" = "team_side")
  ) |>
  filter(coalesce(goalie, FALSE), !coalesce(detail == "Blocked", FALSE), !is.na(x))
inputs <- with(shots, shot_inputs(y * flip, x * flip, rebound, skaters, opponents))
tagged$xg <- NA_real_
tagged$xg[shots$row] <- predict(xg_model, inputs, type = "prob")$.pred_yes

arrow_table(tagged) |>
  mutate(period = cast(period, int16())) |>
  compute() |>
  write_parquet("derived/tagged_events.parquet")

cat("\nEvents per game (", length(ids), "games )\n")
tagged |>
  count(event, source) |>
  mutate(n = round(n / length(ids), 1)) |>
  pivot_wider(names_from = source, values_from = n, values_fill = 0) |>
  print()

shots_on <- sum(official$event != "Penalty Taken" & !official$suspect)
cat(
  "\nOfficial shots the model had tagged itself:",
  round(100 * found / shots_on),
  "% of", shots_on,
  "\nEvents marked suspect:", sum(tagged$suspect), "\n"
)
real <- tagged |> filter(str_detect(source, "AHL"), !is.na(xg))
cat(
  "Expected goals on official shots: ROC AUC",
  round(roc_auc_vec(factor(real$event, c("Goal", "Shot")), real$xg), 3),
  " goals", sum(real$event == "Goal"),
  " expected from all shots", round(sum(tagged$xg, na.rm = TRUE)), "\n"
)

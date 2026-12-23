# Join AHL play-by-play (fastRhockey) to the HALO/Spiideo tracking data.
#
# Writes to derived/ (git-ignored):
#   events.parquet         one row per AHL event, keyed to tracking by game_id, period, frame_idx
#   event_tracking.parquet every tracked player/referee, plus the puck, at each event's frame
#
# Run from the project root: Rscript join_events.R
# Works on whichever games are in data_dir/tracks, so the full set needs no changes.

library(tidyverse)
library(arrow)
library(fastRhockey)

data_dir <- "halo-2027-parquet"
out_dir <- "derived"
search_s <- 8 # game-clock seconds either side of the event time to look for a shot's release

dir.create(file.path(out_dir, "pbp"), recursive = TRUE, showWarnings = FALSE)
halo <- \(...) read_parquet(file.path(data_dir, ...))
name_key <- \(x) {
  str_remove_all(
    str_to_lower(stringi::stri_trans_general(x, "Latin-ASCII")),
    "[^a-z]"
  )
}

# 1. Match each tracked game to its AHL game id ------------------------------

games <- halo("games.parquet") |>
  filter(
    game_id %in%
      str_remove(list.files(file.path(data_dir, "tracks")), "\\.parquet$")
  )

# ahl_schedule() ignores `season` and stops at the oldest 10,000 games (2012), so
# make the same request through the package's own helpers with a shorter window.
schedule <- fastRhockey:::.hockeytech_url(
  "ahl",
  "modulekit",
  "scorebar",
  list(
    numberofdaysback = as.integer(Sys.Date() - as.Date("2026-10-01")) + 1,
    numberofdaysahead = 0,
    limit = 2000,
    league_id = 4
  )
) |>
  fastRhockey:::.hockeytech_api() |>
  fastRhockey:::.parse_hockeytech_schedule() |>
  transmute(
    ahl_game_id = game_id,
    home_team,
    away_team,
    ahl_start = ymd_hms(game_date)
  )

games <- games |>
  inner_join(
    schedule,
    by = c("home_team", "away_team"),
    relationship = "many-to-many"
  ) |>
  filter(abs(as.numeric(ahl_start - scheduled_start, units = "hours")) < 6)
stopifnot(
  "every tracked game needs exactly one AHL game" = setequal(
    games$game_id,
    str_remove(list.files(file.path(data_dir, "tracks")), "\\.parquet$")
  ) &&
    !anyDuplicated(games$game_id)
)

# 2. Download play-by-play (cached, one file per game) -----------------------

get_pbp <- function(game_id, ahl_game_id) {
  cache <- file.path(out_dir, "pbp", paste0(ahl_game_id, ".rds"))
  if (!file.exists(cache)) {
    pbp <- as_tibble(ahl_pbp(ahl_game_id))
    if (nrow(pbp) == 0) {
      stop("No play-by-play returned for AHL game ", ahl_game_id)
    }
    saveRDS(pbp, cache)
  }
  readRDS(cache) |>
    transmute(
      game_id = .env$game_id,
      ahl_game_id = .env$ahl_game_id,
      event_id = row_number(),
      event,
      event_type,
      period = as.integer(period_of_game),
      period_s = as.numeric(ms(time_of_period, quiet = TRUE)),
      team_side = case_when(
        team_id == home_team_id ~ "home",
        team_id == away_team_id ~ "away"
      ),
      player = if_else(
        is.na(player_id),
        NA,
        paste(player_name_first, player_name_last)
      ),
      goalie = if_else(is.na(goalie_id), NA, paste(goalie_first, goalie_last)),
      shot_quality,
      power_play,
      penalty_length,
      x_coord,
      y_coord,
      # goals also appear as a shot row, flagged by `goal`
      stops_play = event %in% c("goal", "penalty") | coalesce(goal, FALSE)
    )
}

rosters <- halo("game_rosters.parquet") |>
  inner_join(
    select(halo("players.parquet"), player_id, name),
    by = "player_id"
  ) |>
  transmute(game_id, player_id, key = name_key(name))

home_dir <- halo("periods.parquet") |>
  transmute(
    game_id,
    period,
    home_sign = if_else(home_attacks_toward == "y_pos", 1, -1)
  )

events <- map2(games$game_id, games$ahl_game_id, get_pbp) |>
  list_rbind() |>
  filter(!is.na(period), !is.na(period_s)) |> # shootout attempts: not in the tracking data
  mutate(player_key = name_key(player), goalie_key = name_key(goalie)) |>
  left_join(
    rename(rosters, player_id = player_id),
    by = c("game_id", "player_key" = "key")
  ) |>
  left_join(
    rename(rosters, goalie_id = player_id),
    by = c("game_id", "goalie_key" = "key")
  ) |>
  left_join(home_dir, by = c("game_id", "period")) |>
  # AHL locations are in feet with the home team always attacking -x. Rotate them
  # into tracking metres, where y runs end to end and teams switch ends.
  mutate(
    event_x = home_sign * y_coord * 0.3048,
    event_y = -home_sign * x_coord * 0.3048
  ) |>
  select(-player_key, -goalie_key, -home_sign)

# 3. Convert the game clock to wall time -------------------------------------
# Tracking has no game clock, but the clock only runs during live play. Live spans
# overrun the clock by about 2.5 s per stoppage, so take that off the end of each one
# (or the whole span if it is shorter), solving for the overrun that gives 20:00.

solve_overrun <- \(live_s) {
  uniroot(
    \(o) sum(pmax(live_s - o, 0)) - 1200,
    c(-1200, max(live_s)),
    tol = 1e-6
  )$root
}

spans <- halo("active_play_spans.parquet") |>
  semi_join(games, by = "game_id") |>
  arrange(game_id, period, span_index) |>
  mutate(live_s = as.numeric(end_time - start_time, units = "secs")) |>
  mutate(
    overrun = if (period[1] <= 3) solve_overrun(live_s) else NA,
    .by = c(game_id, period)
  ) |>
  # Overtime has no fixed length, so use the game's regulation average.
  mutate(
    overrun = coalesce(overrun, mean(overrun, na.rm = TRUE)),
    .by = game_id
  ) |>
  mutate(clock_s = pmax(live_s - overrun, 0)) |>
  mutate(
    clock_end = cumsum(clock_s),
    clock_start = lag(clock_end, default = 0),
    .by = c(game_id, period)
  )

# In some periods live play is missing from the tracking, or a span runs long, and the clock
# drifts by up to a minute from there on. Goals and penalties happen at whistles, so follow
# the drift that best lines them up. It costs 2.5 or more to change the drift and one event
# can't cost more than 4, so a single mistyped time doesn't move the clock.
drifts <- -60:60

find_drift <- function(stops, whistles) {
  miss <- outer(stops, drifts, "+") |>
    apply(1:2, \(x) min(abs(whistles - x), 4)) |>
    matrix(ncol = length(drifts))
  change <- outer(drifts, drifts, \(a, b) {
    (a != b) * (2.5 + 0.1 * pmin(abs(a - b), 20))
  })
  cost <- miss[1, ] + (drifts != 0) * (1 + 0.05 * abs(drifts))
  back <- matrix(0L, length(stops), length(drifts))
  for (k in seq_along(stops)[-1]) {
    total <- cost + change
    back[k, ] <- max.col(-t(total), "first")
    cost <- total[cbind(back[k, ], seq_along(drifts))] + miss[k, ]
  }
  best <- which.min(cost)
  for (k in rev(seq_along(stops))[-1]) {
    best <- c(back[k + 1, best[1]], best)
  }
  drifts[best]
}

# Each event takes the drift at the last goal or penalty before it.
add_drift <- function(id, per, s, stops_play) {
  stops <- sort(unique(s[stops_play]))
  whistles <- filter(spans, game_id == id, period == per)$clock_end
  if (!length(stops)) {
    return(rep(0, length(s)))
  }
  find_drift(stops, whistles)[pmax(1, findInterval(s, stops))]
}

# A goal or penalty belongs to the span whose whistle is nearest. Without this, a time
# typed a second late lands after the restart.
find_span <- function(id, per, s, stops_play) {
  sp <- filter(spans, game_id == id, period == per)
  # left.open: an event at a whistle belongs to the span that just ended
  i <- pmax(1, findInterval(s, sp$clock_start, left.open = TRUE))
  whistle <- map_int(s, \(x) which.min(abs(sp$clock_end - x)))
  sp$span_index[if_else(stops_play, whistle, i)]
}

events <- events |>
  mutate(
    drift = add_drift(game_id[1], period[1], period_s, stops_play),
    clock_s = period_s + drift,
    span_index = find_span(game_id[1], period[1], clock_s, stops_play),
    .by = c(game_id, period)
  ) |>
  left_join(
    select(
      spans,
      game_id,
      period,
      span_index,
      start_time,
      clock_start,
      clock_end
    ),
    by = c("game_id", "period", "span_index")
  ) |>
  mutate(
    whistle_diff = if_else(stops_play, clock_s - clock_end, NA),
    clock_ts = start_time +
      if_else(stops_play, clock_end, clock_s) -
      clock_start
  ) |>
  select(-start_time, -clock_start, -clock_end)

# 4. Pick each event's frame, then attach the tracking -----------------------
# AHL times are typed in by hand and can be seconds off. For shots and goals, search
# around the event time for the frame where the shooter is nearest the recorded spot
# with the puck nearest the shooter. Everything else keeps its clock frame.

join_game <- function(id) {
  ev <- filter(events, game_id == id)
  frames <- halo("frames", paste0(id, ".parquet")) |>
    select(
      period,
      frame_idx,
      ts,
      active_play,
      puck_x,
      puck_y,
      puck_z,
      puck_state
    )
  tracks <- halo("tracks", paste0(id, ".parquet")) |> select(-ts)

  live <- frames |>
    filter(active_play, !is.na(puck_x)) |>
    inner_join(
      filter(spans, game_id == id) |>
        select(
          period,
          frame_span = span_index,
          start_time,
          end_time,
          clock_start,
          clock_end
        ),
      by = join_by(period, between(ts, start_time, end_time))
    ) |>
    mutate(
      clock = pmin(
        clock_start + as.numeric(ts - start_time, units = "secs"),
        clock_end
      )
    ) |>
    select(period, frame_idx, frame_span, clock, puck_x, puck_y)

  clock <- ev |>
    mutate(
      clock_frame = map2_int(period, clock_ts, \(p, t) {
        fr <- frames[frames$period == p, ]
        fr$frame_idx[which.min(abs(as.numeric(fr$ts) - as.numeric(t)))]
      })
    )

  release <- ev |>
    filter(event %in% c("shot", "goal"), !is.na(player_id), !is.na(event_x)) |>
    select(
      event_id,
      period,
      clock_s,
      span_index,
      stops_play,
      player_id,
      event_x,
      event_y
    ) |>
    mutate(from = clock_s - search_s, to = clock_s + search_s) |>
    inner_join(live, by = join_by(period, from <= clock, to >= clock)) |>
    filter(!stops_play | frame_span <= span_index) |> # a goal can't come after its whistle
    inner_join(
      select(tracks, period, frame_idx, player_id, x, y),
      by = c("period", "frame_idx", "player_id")
    ) |>
    mutate(
      spot_dist = sqrt((x - event_x)^2 + (y - event_y)^2),
      puck_dist = sqrt((x - puck_x)^2 + (y - puck_y)^2)
    ) |>
    slice_min(spot_dist + puck_dist, n = 1, by = event_id, with_ties = FALSE) |>
    select(event_id, release_frame = frame_idx, spot_dist, puck_dist)

  ev <- clock |>
    left_join(release, by = "event_id") |>
    mutate(
      frame_idx = coalesce(release_frame, clock_frame),
      frame_match = case_when(
        is.na(release_frame) ~ "clock", # game clock only
        spot_dist < 3 & puck_dist < 2 ~ "close", # shooter within 3 m of the spot and 2 m of the puck
        .default = "loose"
      ),
      # Don't trust the time: no whistle near a goal or penalty, or a shot never found.
      suspect = case_when(
        stops_play ~ abs(whistle_diff) > 4,
        event == "shot" ~ frame_match == "clock",
        .default = FALSE
      )
    ) |>
    select(-clock_frame, -release_frame) |>
    left_join(
      select(frames, period, frame_idx, ts),
      by = c("period", "frame_idx")
    )

  at_event <- ev |>
    select(
      game_id,
      event_id,
      event,
      period,
      frame_idx,
      frame_match,
      event_player_id = player_id
    ) |>
    inner_join(
      tracks,
      by = c("game_id", "period", "frame_idx"),
      relationship = "many-to-many"
    ) |>
    left_join(select(frames, -active_play), by = c("period", "frame_idx"))

  list(events = ev, tracking = at_event)
}

joined <- map(games$game_id, join_game, .progress = TRUE)
events <- map(joined, "events") |> list_rbind()
event_tracking <- map(joined, "tracking") |> list_rbind()

# Keep period as int16, like the tracking files, or arrow refuses to join them.
write_int16 <- \(df, file) {
  arrow_table(df) |>
    mutate(period = cast(period, int16())) |>
    compute() |>
    write_parquet(file.path(out_dir, file))
}
write_int16(events, "events.parquet")
write_int16(event_tracking, "event_tracking.parquet")

# 5. Checks ------------------------------------------------------------------

stopifnot(
  "events must be unique" = !anyDuplicated(events[c("game_id", "event_id")]),
  "every event needs a frame" = !anyNA(events$ts)
)

# The rotation in step 2 relies on this.
wrong_way <- events |>
  filter(event == "shot", team_side == "home") |>
  summarise(x = mean(x_coord, na.rm = TRUE), .by = game_id) |>
  filter(x > 0)
if (nrow(wrong_way)) {
  warning("Home team not attacking -x in: ", toString(wrong_way$game_id))
}

unmatched <- events |>
  filter(!is.na(player), is.na(player_id)) |>
  distinct(game_id, player)
if (nrow(unmatched)) {
  warning("Players not found in rosters: ", toString(unique(unmatched$player)))
}

cat(
  "\nGames:",
  nrow(games),
  " Events:",
  nrow(events),
  "\nGoals/penalties to nearest whistle: median",
  round(median(abs(events$whistle_diff), na.rm = TRUE), 1),
  "s, max",
  round(max(abs(events$whistle_diff), na.rm = TRUE), 1),
  "s\n\n"
)
print(count(events, event, frame_match))
cat("Events with a suspect time:\n")
print(summarise(events, suspect = sum(suspect), of = n(), .by = event))

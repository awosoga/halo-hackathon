# Shared loaders. Both sources become one row per frame in the same units:
#   u = metres along the ice (attack direction), w = metres across, t = seconds
library(tidyverse)

nearest_players <- function(players, frames) {
  d <- players |>
    inner_join(select(frames, frame, pu, pw), by = "frame") |>
    filter(!is.na(pu)) |>
    mutate(d = sqrt((u - pu)^2 + (w - pw)^2)) |>
    arrange(frame, d)
  near <- distinct(d, frame, .keep_all = TRUE) |>
    select(frame, id, side, goalie, d, nu = u, nw = w)
  opp <- d |>
    inner_join(select(near, frame, near_side = side), by = "frame") |>
    filter(side != near_side) |>
    distinct(frame, .keep_all = TRUE) |>
    select(frame, opp_id = id, opp_d = d)
  frames |> left_join(near, by = "frame") |> left_join(opp, by = "frame")
}

# Fill puck gaps up to 0.5 s and remove single-frame spikes.
clean_puck <- function(frames) {
  fix <- function(x) {
    ok <- which(!is.na(x))
    if (length(ok) < 2) {
      return(x)
    }
    gap <- rle(is.na(x))
    long <- inverse.rle(within.list(gap, values <- values & lengths > 15))
    y <- as.numeric(stats::runmed(
      approx(ok, x[ok], seq_along(x), rule = 2)$y,
      5
    ))
    if_else(long, NA, y)
  }
  frames |> mutate(pu = fix(pu), pw = fix(pw), .by = seg)
}

# +1 or -1: the end the home team attacks, read from where the goalies stand.
home_attack <- function(players, frames) {
  players |>
    filter(goalie) |>
    inner_join(select(frames, frame, period), by = "frame") |>
    summarise(u = median(if_else(side == "home", u, -u)), .by = period) |>
    transmute(period, home_att = -sign(u))
}

dots <- tibble(
  du = c(0, rep(c(-21.03, 21.03, -6.06, 6.06), each = 2)),
  dw = c(0, rep(c(-6.85, 6.85), 4))
)

# For each stretch of play: the dot with an opposing pair of players closest to it.
# Also keeps each team's player there, who is the one taking the draw.
find_draws <- function(players, frames) {
  first <- frames |> mutate(k = row_number(), .by = seg) |> filter(k == 1)
  players |>
    inner_join(select(first, frame, seg), by = "frame") |>
    filter(!goalie) |>
    cross_join(dots) |>
    mutate(d = sqrt((u - du)^2 + (w - dw)^2)) |>
    arrange(d) |>
    distinct(seg, frame, du, dw, side, .keep_all = TRUE) |>
    summarise(
      draw_d = if (n() == 2) max(d) else Inf,
      home_c = id[side == "home"][1],
      away_c = id[side == "away"][1],
      .by = c(seg, frame, du, dw)
    ) |>
    slice_min(draw_d, n = 1, by = seg, with_ties = FALSE)
}

build_game <- function(
  game,
  frames,
  players,
  truth = NULL,
  attack = home_attack(players, frames)
) {
  frames <- clean_puck(frames) |> left_join(attack, by = "period")
  list(
    game = game,
    frames = nearest_players(players, frames),
    draws = find_draws(players, frames),
    truth = truth
  )
}

load_bdc <- function(events_file) {
  yr <- dirname(events_file)
  stem <- str_remove(basename(events_file), "\\.?(-\\.)?Events\\.csv$")
  files <- list.files(yr, full.names = TRUE)
  raw <- files[
    str_detect(files, stringr::fixed(stem)) & str_detect(files, "Tracking")
  ] |>
    map(\(f) {
      data.table::fread(
        f,
        na.strings = c("", "n/a"),
        nThread = 1,
        colClasses = list(
          character = c("Period", "Player Id", "Goal Score", "Game Clock")
        )
      )
    }) |>
    list_rbind() |>
    as_tibble()
  if (!"Player Jersey Number" %in% names(raw)) {
    raw$`Player Jersey Number` <- raw$`Player Id`
  }
  raw <- raw |>
    transmute(
      img = as.integer(str_extract(`Image Id`, "\\d+$")),
      period = as.integer(str_replace(Period, "OT", "4")),
      clock = 1200 - as.numeric(ms(`Game Clock`, quiet = TRUE)),
      kind = `Player or Puck`,
      side = str_to_lower(Team),
      id = as.character(`Player Jersey Number`),
      track = `Player Id`,
      u = `Rink Location X (Feet)` * 0.3048,
      w = `Rink Location Y (Feet)` * 0.3048,
      goal = `Goal Score`
    )
  frames <- raw |>
    filter(kind == "Puck") |>
    distinct(period, img, .keep_all = TRUE) |>
    arrange(period, img) |>
    transmute(
      frame = row_number(),
      period,
      img,
      clock,
      t = img / 30,
      pu = u,
      pw = w,
      goal
    ) |>
    mutate(
      seg = cumsum(
        period != lag(period, default = 0) | img - lag(img, default = 0) > 15
      )
    )
  players <- raw |>
    filter(kind == "Player", !is.na(u)) |>
    inner_join(select(frames, frame, period, img), by = c("period", "img")) |>
    transmute(
      frame,
      id,
      side,
      goalie = coalesce(str_detect(id, "(?i)^g"), FALSE),
      u,
      w
    )
  ev <- read_csv(events_file, col_types = cols(.default = "c")) |>
    transmute(
      event_id = row_number(),
      period = as.integer(Period),
      clock = 1200 - as.numeric(ms(Clock)),
      side = if_else(Team == Home_Team, "home", "away"),
      id = str_remove(Player_Id, "\\.0$"),
      event = Event,
      d1 = Detail_1,
      d2 = Detail_2,
      u = as.numeric(X_Coordinate) * 0.3048,
      w = as.numeric(Y_Coordinate) * 0.3048,
      u2 = as.numeric(X_Coordinate_2) * 0.3048,
      w2 = as.numeric(Y_Coordinate_2) * 0.3048,
      id2 = str_remove(Player_Id_2, "\\.0$")
    )
  build_game(stem, frames, players, ev)
}

# Decision rules --------------------------------------------------------------

# Thresholds tuned on 9 Big Data Cup games and goals from 45 NHL games with validate_rules.R.
rules <- list(
  reach = 2.4, # m: a player this close to the puck can be touching it
  min_touch = 0.3, # s: shortest touch
  same_speed = 4.5, # m/s: puck moving with the player (control), or...
  deflect = 16, # m/s: ...puck velocity changed this much, however brief (one-timers, tips)
  merge_gap = 3.5, # s: same player regains the puck within this time = one touch
  min_control = 0.2, # s: in a battle, a briefer touch than this doesn't take the puck off a team
  draw_dist = 3.2, # m: both teams have a player this close to a dot when play starts
  shot_speed = 7.5, # m/s: puck speed just after release
  shot_net = 6, # m: shot line crosses the goal line this close to the middle of the net
  shot_mate = 24.5, # m/s: faster than this is a shot even if a teammate touches it next
  shot_zone = 6.5, # m past centre: shots come from beyond here
  pass_dist = 1, # m: shortest pass
  board_dist = 0.8, # m: puck this close to the boards on the way = indirect
  entry_hold = 1.3, # s: puck stays out, then in, this long around a blue-line crossing
  play_time = 4.4 # s: teammate gets the puck within this time of release = pass, not dump
)
blue <- 7.62
goal_line <- 27.13
half_w <- 12.95
half_u <- 30.48

find_touches <- function(f, r) {
  n <- nrow(f)
  near <- !is.na(f$d) & f$d <= r$reach
  run <- consecutive_id(f$seg, near, if_else(near, paste(f$side, f$id), ""))
  fps <- 30
  tibble(i = seq_len(n), run, near, vrel = f$vrel) |>
    filter(near) |>
    summarise(
      a = min(i),
      b = max(i),
      vrel = min(vrel, Inf, na.rm = TRUE),
      .by = run
    ) |>
    mutate(
      before = pmax(a - 3, 1),
      after = pmin(b + 3, n),
      turn = sqrt(
        (f$vu[after] - f$vu[before])^2 + (f$vw[after] - f$vw[before])^2
      )
    ) |>
    filter(
      (b - a + 1 >= r$min_touch * fps & vrel <= r$same_speed) |
        coalesce(turn, 0) >= r$deflect
    ) |>
    mutate(
      seg = f$seg[a],
      side = f$side[a],
      id = f$id[a],
      goalie = f$goalie[a]
    ) |>
    merge_touches(r$merge_gap * fps) |>
    # Battles: drop a brief touch by one team in the middle of the other team's possession.
    filter(
      !(b - a + 1 < r$min_control * fps &
        !goalie &
        seg == lag(seg, default = -1) &
        seg == lead(seg, default = -1) &
        side != lag(side, default = "") &
        side != lead(side, default = ""))
    ) |>
    merge_touches(r$merge_gap * fps)
}

# Rows are in time order, so each merged touch runs from its first row to its last.
merge_touches <- function(x, gap) {
  if (!nrow(x)) {
    return(x)
  }
  id <- coalesce(x$id, "?")
  start <- which(
    x$seg != lag(x$seg, default = -1) |
      x$side != lag(x$side, default = "") |
      id != lag(id, default = "") |
      x$a - lag(x$b, default = 0) > gap
  )
  out <- x[start, ]
  out$b <- x$b[c(start[-1] - 1, nrow(x))]
  out
}

# Every touch in a game, with what happened to the puck next.
find_plays <- function(g, r = rules) {
  f <- g$frames |>
    mutate(
      vu = (lead(pu, 2) - lag(pu, 2)) / (lead(t, 2) - lag(t, 2)),
      vw = (lead(pw, 2) - lag(pw, 2)) / (lead(t, 2) - lag(t, 2)),
      nvu = (lead(nu, 2) - lag(nu, 2)) / (lead(t, 2) - lag(t, 2)),
      nvw = (lead(nw, 2) - lag(nw, 2)) / (lead(t, 2) - lag(t, 2)),
      vrel = sqrt((vu - nvu)^2 + (vw - nvw)^2),
      .by = seg
    )
  n <- nrow(f)
  seg_end <- tibble(seg = f$seg, i = seq_len(n)) |>
    summarise(end = max(i), .by = seg)

  # Each touch, what happened to the puck after it, and who touched it next.
  tc <- find_touches(f, r) |>
    left_join(seg_end, by = "seg") |>
    mutate(
      att = f$home_att[a] * if_else(side == "home", 1, -1),
      across(c(side, id, goalie, a), lead, .names = "next_{.col}"),
      last = seg != lead(seg, default = -1),
      across(starts_with("next_"), \(x) if_else(last, NA, x)),
      stop = coalesce(next_a, end),
      u = f$pu[b],
      w = f$pw[b],
      uf = u * att,
      u1 = f$pu[a],
      w1 = f$pw[a]
    )

  # Fastest the puck goes in the 0.4 s after release, and where that line meets the goal line.
  ix <- outer(tc$b, 0:12, "+")
  ix[] <- pmin(ix, tc$end)
  sp <- sqrt(f$vu[ix]^2 + f$vw[ix]^2)
  dim(sp) <- dim(ix)
  sp[is.na(sp)] <- 0
  k <- ix[cbind(seq_len(nrow(tc)), max.col(sp, "first"))]
  path <- map2(tc$b, tc$stop, seq)
  tc <- tc |>
    mutate(
      speed = sp[cbind(seq_len(n()), max.col(sp, "first"))],
      fwd = f$vu[k] * att,
      line_w = f$pw[k] + f$vw[k] * (goal_line * att - f$pu[k]) / f$vu[k],
      travel = sqrt((f$pu[stop] - u)^2 + (f$pw[stop] - w)^2),
      loose = (f$t[stop] - f$t[b]),
      boards = map_lgl(path, \(p) {
        any(
          half_w - abs(f$pw[p]) < r$board_dist |
            half_u - abs(f$pu[p]) < r$board_dist,
          na.rm = TRUE
        )
      }),
      stop_uf = f$pu[stop] * att,
      mate = coalesce(next_side == side, FALSE) &
        coalesce(coalesce(next_id, "?") != coalesce(id, "?"), FALSE),
      self = coalesce(next_side == side, FALSE) & !mate,
      opp = coalesce(next_side != side, FALSE)
    )

  # What each release was. First match wins.
  tc <- tc |>
    mutate(
      act = case_when(
        !goalie &
          uf > r$shot_zone &
          uf < goal_line &
          fwd > 0 &
          abs(line_w) < r$shot_net &
          speed >= r$shot_speed &
          (!mate | speed >= r$shot_mate) ~ "Shot",
        !goalie &
          uf < blue &
          !self &
          stop_uf > if_else(uf < -blue, -blue, blue) &
          !(mate & loose < r$play_time) &
          travel >= r$pass_dist ~ "Dump In/Out",
        mate & travel >= r$pass_dist ~ "Play",
        opp & travel >= r$pass_dist ~ "Incomplete Play",
        .default = "none"
      )
    )
  list(f = f, tc = tc)
}

tag_events <- function(g, r = rules) {
  plays <- find_plays(g, r)
  f <- plays$f
  tc <- plays$tc
  n <- nrow(f)

  base <- tc |>
    filter(act != "none") |>
    transmute(
      i = b,
      event = act,
      side,
      id,
      u,
      w,
      detail = case_when(
        act == "Shot" & opp & coalesce(next_goalie, FALSE) ~ "On Net",
        act == "Shot" & opp & stop_uf < goal_line - 2 ~ "Blocked",
        act == "Shot" ~ "Missed",
        act == "Dump In/Out" ~ if_else(
          next_side == side,
          "Retained",
          "Lost",
          "Lost"
        ),
        .default = if_else(boards, "Indirect", "Direct")
      )
    )

  # Gaining the puck. Includes takeaways: tagged separately, only 7% of them were right.
  gains <- tc |>
    mutate(
      prev = lag(act),
      prev_side = lag(side),
      start = seg != lag(seg, default = -1)
    ) |>
    filter(
      start |
        prev %in% c("Shot", "Dump In/Out", "Incomplete Play") |
        side != prev_side
    ) |>
    transmute(
      i = a,
      event = "Puck Recovery",
      side,
      id,
      u = u1,
      w = w1,
      detail = NA_character_
    )

  # Zone entries: puck crosses the attacking blue line while a team has it or sent it.
  tno <- findInterval(seq_len(n), tc$a)
  tno[tno == 0 | f$seg != tc$seg[pmax(tno, 1)]] <- NA
  h <- round(r$entry_hold * 30)
  x <- f$pu * tc$att[tno]
  inside <- x > blue
  was_out <- data.table::frollsum(
    coalesce(!inside, FALSE),
    h,
    align = "right"
  ) ==
    h
  stays_in <- data.table::frollsum(
    coalesce(inside, FALSE),
    h,
    align = "left"
  ) ==
    h
  i <- which(lag(was_out) & stays_in & f$seg == lag(f$seg) & !is.na(tno))
  e <- tc[tno[i], ]
  entries <- tibble(i, e) |>
    mutate(
      detail = case_when(
        i <= b ~ "Carried",
        mate & loose < r$play_time ~ "Played",
        self & loose < r$play_time ~ "Carried",
        .default = "Dumped"
      )
    ) |>
    transmute(
      i,
      event = "Zone Entry",
      side,
      id,
      u = f$pu[i],
      w = f$pw[i],
      detail
    )

  # Faceoffs: opposing players at a dot when play starts. The first team to touch it won.
  faceoffs <- g$draws |>
    filter(draw_d <= r$draw_dist) |>
    inner_join(
      tc |> distinct(seg, .keep_all = TRUE) |> select(seg, side),
      by = "seg"
    ) |>
    transmute(
      i = match(frame, f$frame),
      event = "Faceoff Win",
      side,
      id = if_else(side == "home", home_c, away_c),
      u = du,
      w = dw,
      detail = NA_character_
    )

  # Goals: the last shot before a stoppage, if the next faceoff is at centre ice.
  centre <- g$draws |> filter(draw_d <= r$draw_dist, du == 0)
  last_shot <- tc |>
    filter(act == "Shot") |>
    slice_max(b, n = 1, by = seg) |>
    mutate(next_seg = seg + 1) |>
    filter(
      next_seg %in% centre$seg,
      f$period[b] == f$period[match(next_seg, f$seg)],
      (f$t[end] - f$t[b]) < 5
    )
  base <- base |>
    mutate(event = if_else(event == "Shot" & i %in% last_shot$b, "Goal", event))

  bind_rows(base, gains, entries, faceoffs) |>
    arrange(i) |>
    mutate(
      frame = f$frame[i],
      period = f$period[i],
      t = f$t[i],
      clock = f$clock[i]
    ) |>
    select(frame, period, clock, t, event, detail, side, id, u, w)
}

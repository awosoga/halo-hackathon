# Test the rules on NHL goals (run get_nhl_goals.R first). Official scoring names the last
# players on the scoring team to touch the puck: second assist, first assist, scorer. So the
# tagged touches before each goal should end in exactly that order.
source("event_rules.R")

# One goal clip per stretch of play, 10 frames a second interpolated to 30.
# Returns NULL for a game with no usable clip.
load_nhl <- function(file) {
  x <- readRDS(file)
  goals <- x$pbp |>
    filter(as.character(eventId) %in% names(x$replays)) |>
    transmute(
      event = as.character(eventId),
      side = if_else(isHome, "home", "away"),
      scorer = scoringPlayerId,
      a1 = assist1PlayerId,
      a2 = assist2PlayerId,
      empty_net = is.na(goalieInNetId),
      tip = shotType %in% c("tip-in", "deflected"),
      from = map_dbl(event, \(e) x$replays[[e]]$timeStamp[1] / 10) # UTC seconds
    )
  goalies <- unique(na.omit(x$pbp$goalieInNetId))
  team <- x$pbp |>
    as_tibble() |>
    filter(!is.na(eventOwnerTeamId), !is.na(isHome)) |>
    distinct(eventOwnerTeamId, isHome)
  home <- team$eventOwnerTeamId[team$isHome][1]

  clip <- function(k) {
    r <- x$replays[[goals$event[k]]]
    if (is.null(r) || NROW(r) < 60 || !"puckXCoord" %in% names(r)) {
      return(NULL)
    }
    t <- (r$timeStamp - r$timeStamp[1]) / 10
    grid <- seq(0, max(t), by = 1 / 30)
    up <- function(v) {
      ok <- !is.na(v)
      if (sum(ok) < 2) {
        return(rep(NA_real_, length(grid)))
      }
      y <- approx(t[ok], v[ok], grid)$y
      near <- approx(t, as.numeric(ok), grid)$y
      if_else(near < 1, NA, y) * 0.3048
    }
    n <- sum(str_detect(names(r), "^player\\d+PlayerId$"))
    # The puck can be lost for part of a clip; keep players on the same time grid.
    list(
      frames = tibble(
        clip = k,
        t = grid,
        pu = up(r$puckXCoord),
        pw = up(r$puckYCoord)
      ),
      players = map(seq_len(n), \(i) {
        tibble(
          clip = k,
          t = grid,
          id = first(na.omit(r[[paste0("player", i, "PlayerId")]])),
          side = if_else(
            first(na.omit(r[[paste0("player", i, "TeamId")]])) == home,
            "home",
            "away"
          ),
          u = up(r[[paste0("player", i, "XCoord")]]),
          w = up(r[[paste0("player", i, "YCoord")]])
        )
      }) |>
        list_rbind()
    )
  }
  clips <- compact(map(seq_len(nrow(goals)), clip))
  if (!length(clips)) {
    return(NULL)
  }
  frames <- map(clips, "frames") |>
    list_rbind() |>
    mutate(frame = row_number(), period = clip, seg = clip, clock = t)
  players <- map(clips, "players") |>
    list_rbind() |>
    filter(!is.na(u), !is.na(id)) |>
    inner_join(select(frames, frame, clip, t), by = c("clip", "t")) |>
    transmute(
      frame,
      id = as.character(id),
      side,
      goalie = id %in% goalies,
      u,
      w
    )

  # The goal: the puck's first frame in a net that it then stays in or near.
  net <- frames |>
    filter(!is.na(pu)) |>
    mutate(
      in_net = between(abs(pu), 27.0, 28.4) & abs(pw) < 1.05,
      stays = lead(abs(pu), 6, default = 27.5) > 25.5 &
        abs(lead(pw, 6, default = 0)) < 2.5,
      .by = clip
    ) |>
    filter(in_net & stays) |>
    slice_min(frame, n = 1, by = clip) |>
    transmute(clip, goal_frame = frame, end = sign(pu))
  goals <- goals |>
    mutate(clip = row_number()) |>
    inner_join(net, by = "clip") |>
    mutate(across(c(scorer, a1, a2), as.character))
  attack <- goals |>
    transmute(period = clip, home_att = end * if_else(side == "home", 1, -1))
  frames <- semi_join(frames, goals, by = "clip")
  players <- semi_join(players, frames, by = "frame")
  g <- build_game(as.character(x$game), frames, players, goals, attack)

  # Official shot attempts, takeaways and giveaways in each clip before the goal. Event times
  # and replay times are both UTC and agree to about a second.
  g$official <- x$pbp |>
    filter(
      eventTypeDescKey %in%
        c("shot-on-goal", "missed-shot", "blocked-shot", "takeaway", "giveaway")
    ) |>
    transmute(
      type = eventTypeDescKey,
      side = if_else(isHome, "home", "away"),
      id = as.character(coalesce(shootingPlayerId, playerId)),
      at,
      eu = xCoord * 0.3048,
      ew = yCoord * 0.3048
    ) |>
    cross_join(
      goals |>
        transmute(clip, from, goal_t = frames$t[match(goal_frame, frames$frame)])
    ) |>
    mutate(clock = at - from) |>
    filter(!is.na(id), clock > 0.5, clock < goal_t - 0.3)
  g
}

# For each goal: were the scorer's shot and the assisting passes tagged?
score_nhl <- function(g, r) {
  plays <- find_plays(g, r)
  tc <- plays$tc |>
    mutate(fa = plays$f$frame[a], fb = plays$f$frame[b], act = act) |>
    select(clip = seg, fa, fb, side, id, act)
  map(seq_len(nrow(g$truth)), \(k) {
    e <- g$truth[k, ]
    # Scoring-team touches up to the goal, with repeat touches by one player collapsed.
    t <- tc |>
      filter(clip == e$clip, side == e$side, fa <= e$goal_frame) |>
      filter(id != lead(id, default = "")) |>
      slice_tail(n = 3)
    ids <- rev(c(rep(NA, 3), t$id))[1:3]
    acts <- rev(c(rep(NA, 3), t$act))[1:3]
    tibble(
      game = g$game,
      clip = e$clip,
      scorer = coalesce(ids[1] == e$scorer, FALSE),
      shot = scorer & coalesce(acts[1] == "Shot", FALSE),
      a1 = if (is.na(e$a1)) NA else scorer & coalesce(ids[2] == e$a1, FALSE),
      pass1 = if (is.na(e$a1)) NA else a1 & coalesce(acts[2] == "Play", FALSE),
      a2 = if (is.na(e$a2)) NA else a1 & coalesce(ids[3] == e$a2, FALSE),
      n_before = nrow(t)
    )
  }) |>
    list_rbind()
}

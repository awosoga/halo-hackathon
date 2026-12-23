# Models for what happened at each touch of the puck:
#   release: Play, Incomplete Play, Dump In/Out, Shot or none, judged when the puck leaves
#   gain:    Puck Recovery or none, judged when the touch starts. Includes takeaways, which
#            can't be told apart reliably (23% right as their own type).
# Candidates are found with very loose rules, and the models decide which are real.
#
#   Rscript touch_model.R release     cross-validate, test on NHL goals, save derived/release_model.rds
#   Rscript touch_model.R gain        cross-validate, save derived/gain_model.rds
source("entry_model.R") # rules, loaders, scoring, tidymodels helpers

loose <- modifyList(
  rules,
  list(
    reach = 3,
    min_touch = 0.06,
    same_speed = 100,
    merge_gap = 0.25,
    min_control = 0
  )
)
tasks <- list(
  release = c("none", "Play", "Incomplete Play", "Dump In/Out", "Shot"),
  gain = c("none", "Puck Recovery")
)
# Goals count as shots (the AHL feed says which were goals) and takeaways as recoveries.
fold_events <- \(x) {
  case_match(x, "Goal" ~ "Shot", "Takeaway" ~ "Puck Recovery", .default = x)
}

# The puck and players at set moments before and after frame i, seen by one player's team.
snapshots <- function(f, i, side, id, att) {
  n <- nrow(f)
  first <- tapply(seq_len(n), f$seg, min)[as.character(f$seg[i])]
  last <- tapply(seq_len(n), f$seg, max)[as.character(f$seg[i])]
  speed <- sqrt(f$vu^2 + f$vw^2)
  map(c(-90, -60, -30, -15, -6, 0, 6, 12, 20, 30, 45, 60, 90, 120), \(off) {
    j <- i + off
    j[j < first | j > last] <- NA
    ours <- as.numeric(f$side[j] == side)
    tibble(
      x = f$pu[j] * att,
      wide = abs(f$pw[j]),
      speed = speed[j],
      ours,
      self = as.numeric(coalesce(f$id[j] == id, FALSE)),
      d = f$d[j],
      mine = if_else(ours == 1, f$d[j], f$opp_d[j]),
      theirs = if_else(ours == 1, f$opp_d[j], f$d[j])
    ) |>
      rename_with(\(v) paste0(v, if_else(off < 0, "_b", "_a"), abs(off)))
  }) |>
    list_cbind()
}

# Neighbouring touches by the stricter rules, as context.
neighbours <- function(i, side, id, att, seg, s, step, prefix) {
  k <- findInterval(i, s$a) + step
  k[k < 1 | k > nrow(s)] <- NA
  k[s$seg[k] != seg] <- NA
  tibble(
    ours = as.numeric(s$side[k] == side),
    self = as.numeric(coalesce(s$id[k] == id, FALSE)),
    start = (s$a[k] - i) / 30,
    end = (s$b[k] - i) / 30,
    x = s$u1[k] * att,
    goalie = as.numeric(s$goalie[k])
  ) |>
    rename_with(\(v) paste0(prefix, "_", v))
}

touch_candidates <- function(g, task) {
  L <- find_plays(g, loose)
  S <- find_plays(g, rules)$tc
  f <- L$f
  tc <- L$tc
  i <- if (task == "release") tc$b else tc$a
  bind_cols(
    tibble(
      game = g$game,
      cand = seq_along(i),
      i,
      frame = f$frame[i],
      period = f$period[i],
      clock = f$clock[i],
      t = f$t[i],
      side = tc$side,
      id = tc$id,
      u = f$pu[i],
      w = f$pw[i],
      boards = tc$boards,
      to_goalie = coalesce(tc$next_goalie, FALSE),
      next_same = coalesce(tc$next_side == tc$side, FALSE),
      stop_uf = tc$stop_uf
    ),
    tibble(
      goalie = as.numeric(tc$goalie),
      len = (tc$b - tc$a) / 30,
      peak = tc$speed,
      fwd = tc$fwd,
      aim = pmin(abs(tc$line_w), 50),
      travel = tc$travel,
      gap = tc$loose,
      hits_boards = as.numeric(tc$boards),
      next_mate = as.numeric(tc$mate),
      next_opp = as.numeric(tc$opp),
      next_g = as.numeric(tc$next_goalie),
      end_x = tc$stop_uf,
      moved = sqrt((tc$u - tc$u1)^2 + (tc$w - tc$w1)^2),
      play_s = pmin(
        (i - tapply(seq_len(nrow(f)), f$seg, min)[as.character(tc$seg)]) / 30,
        20
      ),
      prev_ours = as.numeric(if_else(
        lag(tc$seg) == tc$seg,
        lag(tc$side) == tc$side,
        NA
      )),
      prev_gap = if_else(lag(tc$seg) == tc$seg, (tc$a - lag(tc$b)) / 30, NA),
      prev_act = as.numeric(factor(
        if_else(lag(tc$seg) == tc$seg, lag(tc$act), NA),
        c(tasks$release)
      ))
    ),
    snapshots(f, i, tc$side, tc$id, tc$att),
    neighbours(i, tc$side, tc$id, tc$att, tc$seg, S, 0, "now"),
    neighbours(i, tc$side, tc$id, tc$att, tc$seg, S, 1, "next"),
    neighbours(i, tc$side, tc$id, tc$att, tc$seg, S, 2, "after"),
    neighbours(i, tc$side, tc$id, tc$att, tc$seg, S, -1, "before")
  )
}
not_inputs <- c(
  "game",
  "cand",
  "i",
  "frame",
  "period",
  "clock",
  "t",
  "side",
  "id",
  "u",
  "w",
  "boards",
  "to_goalie",
  "next_same",
  "stop_uf"
)

# Attach labels: same team, near in time and place, the named player preferred; each used once.
label_touches <- function(cands, g, task) {
  m <- g$truth |>
    mutate(event = fold_events(event)) |>
    filter(event %in% tasks[[task]]) |>
    mutate(lo = clock - 2.5, hi = clock + 2.5) |>
    select(
      event_id,
      period,
      side,
      lo,
      hi,
      lc = clock,
      lu = u,
      lw = w,
      lid = id,
      label = event
    ) |>
    inner_join(
      select(cands, cand, period, side, cc = clock, id, u, w),
      by = join_by(period, side, lo <= cc, hi >= cc)
    ) |>
    mutate(
      dist = sqrt((u - lu)^2 + (w - lw)^2),
      cost = abs(cc - lc) + dist / 2 + 2 * !coalesce(id == lid, FALSE)
    ) |>
    filter(dist <= 8) |>
    arrange(cost)
  used_e <- used_c <- rep(FALSE, 1e5)
  keep <- logical(nrow(m))
  for (k in seq_len(nrow(m))) {
    if (!used_e[m$event_id[k]] && !used_c[m$cand[k]]) {
      keep[k] <- used_e[m$event_id[k]] <- used_c[m$cand[k]] <- TRUE
    }
  }
  cands |>
    filter(period %in% g$periods) |>
    left_join(select(m[keep, ], cand, label), by = "cand") |>
    mutate(label = factor(coalesce(label, "none"), tasks[[task]]))
}

touch_workflow <- function(d) {
  workflow() |>
    add_recipe(
      recipe(label ~ ., data = d) |>
        update_role(any_of(not_inputs), new_role = "id") |>
        update_role_requirements("id", bake = FALSE)
    ) |>
    add_model(
      boost_tree(
        trees = 250,
        tree_depth = 5,
        learn_rate = 0.06,
        min_n = 10,
        sample_size = 0.7,
        mtry = 0.3
      ) |>
        set_engine(
          "xgboost",
          counts = FALSE,
          nthread = 1,
          tree_method = "hist",
          max_bin = 64
        ) |>
        set_mode("classification")
    )
}

# Predict each game with a model trained on the others. `extra` rows only ever train.
cross_predict <- function(d, extra = NULL) {
  par_map(
    unique(d$game),
    \(k) {
      m <- fit(touch_workflow(d), bind_rows(filter(d, game != k), extra))
      bind_cols(
        select(filter(d, game == k), any_of(not_inputs), label),
        predict(m, filter(d, game == k), type = "prob")
      )
    },
    mc.preschedule = FALSE
  ) |>
    list_rbind()
}

# For each event type, the cut-off with the best F1.
best_cuts <- function(p, types) {
  map_dbl(set_names(types), \(k) {
    cuts <- seq(0.1, 0.7, 0.05)
    f1 <- map_dbl(cuts, \(x) {
      on <- p[[paste0(".pred_", k)]] >= x
      2 * sum(on & p$label == k) / (sum(on) + sum(p$label == k))
    })
    cuts[which.max(f1)]
  })
}

# Keep touches that clear a cut-off. Flickers of one touch by one player count once.
pick_touches <- function(p, cuts) {
  score <- sapply(names(cuts), \(k) p[[paste0(".pred_", k)]] / cuts[[k]])
  score <- matrix(score, ncol = length(cuts))
  p |>
    mutate(
      event = names(cuts)[max.col(score, "first")],
      score = do.call(pmax, as.data.frame(score))
    ) |>
    filter(score >= 1) |>
    arrange(game, side, id, t) |>
    mutate(
      burst = cumsum(t - lag(t, default = -Inf) > 0.7),
      .by = c(game, side, id)
    ) |>
    slice_max(score, n = 1, by = c(game, side, id, burst), with_ties = FALSE) |>
    arrange(game, i)
}

touch_tags <- function(p) {
  transmute(
    p,
    game,
    frame,
    period,
    clock,
    t,
    event,
    side,
    id,
    u,
    w,
    detail = case_when(
      event %in% c("Play", "Incomplete Play") ~ if_else(
        boards,
        "Indirect",
        "Direct"
      ),
      event == "Dump In/Out" ~ if_else(next_same, "Retained", "Lost"),
      event == "Shot" & to_goalie ~ "On Net",
      event == "Shot" & stop_uf < goal_line - 2 ~ "Blocked",
      event == "Shot" ~ "Missed"
    )
  )
}

# Tags for every game, with each game's cut-offs chosen on the others.
cross_tags <- function(p, types) {
  map(unique(p$game), \(k) {
    pick_touches(filter(p, game == k), best_cuts(filter(p, game != k), types))
  }) |>
    list_rbind() |>
    touch_tags()
}

# Score tags game by game.
score_tags <- function(games, tags, types) {
  map(games, \(g) {
    g$truth <- mutate(g$truth, event = fold_events(event)) |>
      filter(event %in% types)
    score_game(g, tags = filter(tags, game == g$game, event %in% types))
  }) |>
    list_rbind()
}

# The candidate touch behind each official NHL event of these types: same player, within
# 1.75 s, nearest the official spot. (A block is recorded where it was blocked, not shot.)
match_official <- function(g, cands, types) {
  g$official |>
    mutate(k = row_number()) |>
    filter(type %in% types) |>
    inner_join(
      select(cands, cand, clip = period, id, cc = clock, u, w),
      by = c("clip", "id"),
      relationship = "many-to-many"
    ) |>
    mutate(
      dist = if_else(
        type == "blocked-shot",
        0,
        sqrt((u - eu)^2 + (w - ew)^2)
      ),
      cost = abs(cc - clock) + dist / 4
    ) |>
    filter(abs(cc - clock) <= 1.75, cost <= 3) |>
    arrange(cost) |>
    distinct(k, .keep_all = TRUE) |>
    pull(cand) |>
    unique()
}
attempts <- c("shot-on-goal", "missed-shot", "blocked-shot")

# NHL goals as extra training rows for the release model. The scorer's last touch was a shot,
# the first assister's last touch before it was a pass, and no other teammate released the
# puck in between. Official shot attempts earlier in the clip are shots too, including when an
# assist was really a shot that left a rebound. Assists on tipped goals could be either, so
# they are left out.
label_nhl <- function(g) {
  d <- touch_candidates(g, "release")
  shots <- match_official(g, d, attempts)
  goals <- map(seq_len(nrow(g$truth)), \(k) {
    e <- g$truth[k, ]
    c <- d |> filter(period == e$clip, side == e$side, frame <= e$goal_frame)
    shot <- tail(which(c$id == e$scorer), 1)
    if (!length(shot)) {
      return(NULL)
    }
    pass <- tail(which(c$id == coalesce(e$a1, "") & seq_along(c$id) < shot), 1)
    c$label <- "none"
    c$label[shot] <- "Shot"
    c$label[pass] <- if (e$tip) NA else "Play"
    c$label[c$cand %in% shots] <- "Shot"
    from <- if (length(pass)) pass else shot
    c |>
      slice(from:shot) |>
      filter(!is.na(label), label != "none" | id != e$scorer)
  }) |>
    list_rbind()
  earlier <- d |>
    filter(cand %in% setdiff(shots, goals$cand)) |>
    mutate(label = "Shot")
  bind_rows(goals, earlier) |>
    mutate(label = factor(label, tasks$release), game = paste0("nhl", game))
}

# How often the tags agree with official NHL scoring. For goals: is the last shot tag the
# scorer's, and the last pass tag before it the first assister's (leaving out tipped goals and
# assists that were really shots)? For attempts that didn't score: is there a shot tag by that
# player within 1.75 s, or was it called a pass?
score_goals <- function(games, tags) {
  map(games, \(g) {
    t <- tags |>
      mutate(event = fold_events(event)) |>
      filter(game == g$game, event %in% c("Shot", "Play", "Incomplete Play"))
    tries <- filter(g$official, type %in% attempts)
    goals <- map(seq_len(nrow(g$truth)), \(k) {
      e <- g$truth[k, ]
      x <- t |>
        filter(period == e$clip, side == e$side, frame <= e$goal_frame) |>
        arrange(frame)
      shot <- slice_tail(filter(x, event == "Shot"), n = 1)
      pass <- slice_tail(filter(x, event == "Play"), n = 1)
      rebound <- any(
        tries$clip == e$clip & tries$id == e$a1 & tries$goal_t - tries$clock < 4
      )
      tibble(
        shot = nrow(shot) > 0 && coalesce(shot$id == e$scorer, FALSE),
        pass = if (is.na(e$a1) || e$tip || rebound) {
          NA
        } else {
          nrow(pass) > 0 && coalesce(pass$id == e$a1, FALSE)
        }
      )
    }) |>
      list_rbind()
    other <- map(seq_len(nrow(tries)), \(k) {
      e <- tries[k, ]
      x <- t$event[
        t$period == e$clip & t$id == e$id & abs(t$clock - e$clock) <= 1.75
      ]
      tibble(
        other_shot = "Shot" %in% x,
        called_pass = !other_shot && length(x) > 0
      )
    }) |>
      list_rbind()
    bind_rows(goals, other)
  }) |>
    list_rbind() |>
    summarise(
      goals = sum(!is.na(shot)),
      passes = sum(!is.na(pass)),
      other_shots = sum(!is.na(other_shot)),
      across(c(shot, pass, other_shot, called_pass), \(v) mean(v, na.rm = TRUE))
    )
}

if (sys.nframe() == 0) {
  task <- commandArgs(TRUE)[1]
  types <- tasks[[task]][-1]
  set.seed(1)
  games <- load_games()
  d <- par_map(games, \(g) label_touches(touch_candidates(g, task), g, task)) |>
    list_rbind()

  # NHL clips help on NHL tracking and make no difference on the AHL's. Takeaways, giveaways
  # and zone entries from the same clips didn't improve their models, so only this one uses them.
  extra <- NULL
  if (task == "release") {
    nhl <- load_nhl_games()
    extra <- par_map(nhl$tune, label_nhl) |> list_rbind()
    cat("\nTraining rows from", length(nhl$tune), "NHL games:\n")
    print(table(extra$label))
  }

  cat("\nBig Data Cup, each game predicted from the others:\n")
  p <- cross_predict(d, extra)
  rule <- par_map(games, \(g) {
    mutate(tag_events(g), game = g$game, event = fold_events(event))
  }) |>
    list_rbind()
  model <- cross_tags(p, types)
  by_game <- list(
    rule = score_tags(games, rule, types),
    model = score_tags(games, model, types),
    luck = score_tags(games, mutate(model, clock = clock + 37), types)
  )
  map(by_game, total) |>
    list_rbind(names_to = "method") |>
    arrange(event, desc(method)) |>
    select(event, method, labels, tags, recall, precision, f1, right_player) |>
    mutate(across(where(is.double), \(v) round(v, 2))) |>
    print(width = 130)
  inner_join(
    by_game$rule,
    by_game$model,
    by = c("event", "game"),
    suffix = c(".r", ".m")
  ) |>
    summarise(
      model_wins = sum(
        hits.m / (labels.m + tags.m) > hits.r / (labels.r + tags.r)
      ),
      games = n(),
      .by = event
    ) |>
    print()

  cuts <- best_cuts(p, types)
  final <- fit(touch_workflow(d), bind_rows(d, extra))
  if (task == "release") {
    cat("\nHeld-out NHL goals:\n")
    nhl_tags <- par_map(nhl$test, \(g) {
      x <- touch_candidates(g, task)
      list(
        model = bind_cols(x, predict(final, x, type = "prob")) |>
          pick_touches(cuts) |>
          touch_tags(),
        rule = mutate(tag_events(g), game = g$game)
      )
    })
    map(c(rule = "rule", model = "model"), \(k) {
      score_goals(nhl$test, list_rbind(map(nhl_tags, k)))
    }) |>
      list_rbind(names_to = "method") |>
      print()
  }
  m <- total(by_game$model)
  saveRDS(
    list(fit = final, cuts = cuts, precision = set_names(m$precision, m$event)),
    paste0("derived/", task, "_model.rds")
  )
}

# Tag one game with a saved model.
tag_touches <- function(g, model, task) {
  x <- touch_candidates(g, task)
  bind_cols(x, predict(model$fit, x, type = "prob")) |>
    pick_touches(model$cuts) |>
    touch_tags()
}

# Zone entries: every time the puck crosses a blue line into a zone, decide whether the
# attacking team really entered, and how (Carried, Dumped or Played).
#
#   Rscript entry_model.R      cross-validate by game, then save derived/entry_model.rds
#
# Trained on Big Data Cup labels. Run from the project root.
source("validate_rules.R") # rules, loaders and scoring
suppressPackageStartupMessages(library(tidymodels))

entry_types <- c("none", "Carried", "Dumped", "Played")

# One row per blue-line crossing, with what the puck and players did around it.
entry_candidates <- function(g, r = rules) {
  plays <- find_plays(g, r)
  f <- plays$f |>
    mutate(known = !is.na(pu)) |>
    group_by(seg) |>
    fill(pu, pw, .direction = "down") |>
    ungroup()
  tc <- plays$tc
  n <- nrow(f)
  ends <- tapply(seq_len(n), f$seg, max)[as.character(f$seg)]
  starts <- tapply(seq_len(n), f$seg, min)[as.character(f$seg)]
  last_touch <- findInterval(seq_len(n), tc$a)

  map(c("home", "away"), \(s) {
    att <- f$home_att * if_else(s == "home", 1, -1)
    x <- f$pu * att
    inside <- coalesce(x >= blue, FALSE)
    i <- which(
      inside &
        !lag(inside, default = FALSE) &
        f$seg == lag(f$seg, default = -1) &
        !is.na(lag(x))
    )
    if (!length(i)) {
      return(NULL)
    }
    # Seconds since/until a condition last/next held, capped at 10.
    since <- \(cond) {
      k <- cummax(if_else(cond, seq_len(n), 0L))
      (i - pmax(k[i - 1], starts[i] - 1)) / 30
    }
    until <- \(cond) {
      k <- rev(cummin(rev(if_else(cond, seq_len(n), n + 1L))))
      (pmin(k[i], ends[i] + 1) - i) / 30
    }
    at <- \(v, off) {
      j <- i + off
      if_else(j >= starts[i] & j <= ends[i], v[pmin(pmax(j, 1), n)], NA)
    }
    mine <- if_else(f$side == s, f$d, f$opp_d)
    theirs <- if_else(f$side == s, f$opp_d, f$d)

    p <- last_touch[i]
    p[p == 0 | tc$seg[pmax(p, 1)] != f$seg[i]] <- NA
    q <- if_else(is.na(p), findInterval(i, tc$a) + 1L, p + 1L)
    q[q > nrow(tc) | tc$seg[pmin(q, nrow(tc))] != f$seg[i]] <- NA
    pp <- p - 1L
    pp[pp < 1 | tc$seg[pmax(pp, 1)] != f$seg[i]] <- NA

    tibble(
      i,
      frame = f$frame[i],
      side = s,
      period = f$period[i],
      clock = f$clock[i],
      t = f$t[i],
      u = f$pu[i],
      w = f$pw[i],
      # Credit the attacker who last touched it, or else the one nearest the puck.
      id = if_else(
        coalesce(tc$side[p] == s, FALSE),
        tc$id[p],
        if_else(f$side[i] == s, f$id[i], f$opp_id[i])
      ),
      # puck
      fwd = f$vu[i] * att[i],
      across = abs(f$vw[i]),
      wide = abs(f$pw[i]),
      puck_seen = as.numeric(f$known[i]),
      out_s = pmin(since(inside), 10),
      in_s = pmin(until(!inside), 10),
      own_end_s = pmin(since(coalesce(x < -blue, FALSE)), 10),
      play_s = pmin((i - starts[i]) / 30, 10),
      x_b2 = at(x, -60),
      x_b1 = at(x, -30),
      x_a05 = at(x, 15),
      x_a1 = at(x, 30),
      x_a2 = at(x, 60),
      x_a4 = at(x, 120),
      # nearest attacker and defender
      mine_b1 = at(mine, -30),
      mine_0 = mine[i],
      mine_a05 = at(mine, 15),
      mine_a1 = at(mine, 30),
      mine_a2 = at(mine, 60),
      theirs_b1 = at(theirs, -30),
      theirs_0 = theirs[i],
      theirs_a05 = at(theirs, 15),
      theirs_a1 = at(theirs, 30),
      theirs_a2 = at(theirs, 60),
      # last touch before, and the one before that
      last_mine = as.numeric(tc$side[p] == s),
      held = as.numeric(i <= tc$b[p]),
      gone_s = pmax(i - tc$b[p], 0) / 30,
      last_len = (tc$b[p] - tc$a[p]) / 30,
      last_x = tc$u[p] * att[i],
      last_speed = tc$speed[p],
      last_goalie = as.numeric(tc$goalie[p]),
      prev_mine = as.numeric(tc$side[pp] == s),
      # next touch
      next_mine = as.numeric(tc$side[q] == s),
      next_s = pmin((tc$a[q] - i) / 30, 10),
      next_x = tc$u1[q] * att[i],
      next_len = (tc$b[q] - tc$a[q]) / 30,
      next_goalie = as.numeric(tc$goalie[q]),
      same_player = as.numeric(coalesce(tc$id[q] == tc$id[p], FALSE))
    )
  }) |>
    list_rbind() |>
    arrange(i) |>
    mutate(cand = row_number(), game = g$game)
}

# Attach labels: same team, within 3 s, nearest crossing first, each used once.
label_entries <- function(cands, g) {
  m <- g$truth |>
    filter(event == "Zone Entry") |>
    mutate(lo = clock - 3, hi = clock + 3) |>
    select(
      event_id,
      period,
      side,
      lo,
      hi,
      lc = clock,
      lu = u,
      lw = w,
      type = d1
    ) |>
    inner_join(
      select(cands, cand, period, side, cc = clock, u, w),
      by = join_by(period, side, lo <= cc, hi >= cc)
    ) |>
    mutate(cost = abs(cc - lc) + sqrt((u - lu)^2 + (w - lw)^2) / 3) |>
    arrange(cost)
  keep <- logical(nrow(m))
  for (k in seq_len(nrow(m))) {
    keep[k] <- !any(
      m$event_id[keep] == m$event_id[k] | m$cand[keep] == m$cand[k]
    )
  }
  cands |>
    filter(period %in% g$periods) |>
    left_join(select(m[keep, ], cand, type), by = "cand") |>
    mutate(type = factor(coalesce(type, "none"), entry_types))
}

entry_workflow <- function(d) {
  not_inputs <- c(
    "i",
    "frame",
    "side",
    "period",
    "clock",
    "t",
    "u",
    "w",
    "id",
    "cand",
    "game"
  )
  workflow() |>
    add_recipe(
      recipe(type ~ ., data = d) |>
        update_role(all_of(not_inputs), new_role = "id") |>
        update_role_requirements("id", bake = FALSE)
    ) |>
    add_model(
      boost_tree(
        trees = tune(),
        tree_depth = tune(),
        learn_rate = tune(),
        min_n = 5,
        sample_size = 0.7,
        mtry = 0.5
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

# Turn class probabilities into: chance of an entry, and the likeliest type if it is one.
add_entry_probs <- function(d) {
  p <- as.matrix(d[paste0(".pred_", entry_types[-1])])
  mutate(
    d,
    p_entry = 1 - .pred_none,
    detail = entry_types[-1][max.col(p, "first")]
  )
}

# Keep likely entries; a puck bouncing over the line counts once.
pick_entries <- function(d, cut) {
  d |>
    filter(p_entry >= cut) |>
    arrange(game, side, t) |>
    mutate(
      burst = cumsum(t - lag(t, default = -Inf) > 2),
      .by = c(game, side)
    ) |>
    slice_max(p_entry, n = 1, by = c(game, side, burst), with_ties = FALSE) |>
    arrange(game, i)
}

# The cut-off with the best F1 on these predictions.
best_cut <- function(d) {
  cuts <- seq(0.2, 0.8, 0.05)
  f1 <- map_dbl(cuts, \(k) {
    q <- pick_entries(d, k)
    2 * sum(q$type != "none") / (nrow(q) + sum(d$type != "none"))
  })
  cuts[which.max(f1)]
}

entry_tags <- function(d) {
  transmute(
    d,
    game,
    frame,
    period,
    clock,
    t,
    event = "Zone Entry",
    detail,
    side,
    id,
    u,
    w
  )
}

grid <- tribble(
  ~trees , ~tree_depth , ~learn_rate ,
     150 ,           2 , 0.06        , 150 , 3 , 0.06 , 150 , 4 , 0.06 , 300 , 3 , 0.03 , 300 , 5 , 0.03
)

# Choose settings and cut-off by resampling whole games within d, then fit on all of d.
train_entries <- function(d, v = 4) {
  wf <- entry_workflow(d)
  tuned <- tune_grid(
    wf,
    group_vfold_cv(d, group = game, v = v),
    grid = grid,
    metrics = metric_set(mn_log_loss),
    control = control_grid(save_pred = TRUE)
  )
  best <- select_best(tuned, metric = "mn_log_loss")
  resampled <- collect_predictions(tuned, parameters = best) |>
    arrange(.row) |>
    select(starts_with(".pred_"), -any_of(".pred_class")) |>
    bind_cols(d) |>
    add_entry_probs()
  list(
    fit = fit(finalize_workflow(wf, best), d),
    cut = best_cut(resampled),
    settings = best
  )
}

predict_entries <- function(model, cands) {
  augment(model$fit, cands) |> add_entry_probs()
}

if (sys.nframe() == 0) {
  set.seed(1)
  games <- load_games()
  names(games) <- map_chr(games, "game")
  d <- par_map(games, \(g) label_entries(entry_candidates(g), g)) |>
    list_rbind()
  cat(
    "Crossings:",
    nrow(d),
    " labelled entries among them:",
    sum(d$type != "none"),
    "\n"
  )

  # Nested resampling: each game is predicted by a model whose settings, cut-off and
  # training data all come from the other games.
  outer <- par_map(
    names(games),
    \(k) {
      m <- train_entries(filter(d, game != k))
      list(
        pred = predict_entries(m, filter(d, game == k)),
        settings = mutate(m$settings, cut = m$cut, game = k)
      )
    },
    mc.preschedule = FALSE
  )
  pred <- map(outer, "pred") |> list_rbind()
  settings <- map(outer, "settings") |> list_rbind()
  picked <- map2(names(games), settings$cut, \(k, cut) {
    pick_entries(filter(pred, game == k), cut)
  }) |>
    list_rbind()
  cat("\nSettings chosen across the", length(games), "folds:\n")
  count(settings, trees, tree_depth, learn_rate) |> print()
  cat(
    "Cut-offs:",
    range(settings$cut),
    " ROC AUC, entry or not:",
    round(
      roc_auc_vec(factor(pred$type != "none", c(TRUE, FALSE)), pred$p_entry),
      3
    ),
    "\n\n"
  )

  score_entries <- function(tags) {
    map(games, \(g) score_game(g, tags = filter(tags, game == g$game))) |>
      list_rbind() |>
      filter(event == "Zone Entry")
  }
  rule <- par_map(games, \(g) mutate(tag_events(g), game = g$game)) |>
    list_rbind() |>
    filter(event == "Zone Entry") |>
    score_entries()
  model <- score_entries(entry_tags(picked))
  list(
    rule = rule,
    `every crossing` = score_entries(entry_tags(pick_entries(
      mutate(pred, p_entry = 1),
      0
    ))),
    model = model,
    `model, by luck` = score_entries(mutate(
      entry_tags(picked),
      clock = clock + 37
    ))
  ) |>
    map(total) |>
    list_rbind(names_to = "method") |>
    select(-event) |>
    mutate(across(where(is.double), \(v) round(v, 2))) |>
    print(width = 130)
  f1 <- \(x) 2 * x$hits / (x$labels + x$tags)
  cat(
    "Model beats rule in",
    sum(f1(model) > f1(rule)),
    "of",
    length(games),
    "games. F1 by game:",
    sort(round(f1(model), 2)),
    "\n"
  )
  cat("\nBy type (tags matched to a labelled crossing):\n")
  picked |>
    count(labelled = type, tagged = detail) |>
    pivot_wider(names_from = tagged, values_from = n) |>
    print()

  final <- train_entries(d)
  cat("\nMost useful inputs:\n")
  xgboost::xgb.importance(model = extract_fit_engine(final$fit)) |>
    as_tibble() |>
    slice_head(n = 10) |>
    transmute(Feature, share = round(Gain, 2)) |>
    print()
  final$precision <- sum(model$hits) / sum(model$tags)
  saveRDS(final, "derived/entry_model.rds")
}

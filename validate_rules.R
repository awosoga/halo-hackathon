# Tune and test the decision rules on Big Data Cup 2025 + 2026 games, which have both
# tracking and hand-labelled events (bdc/2025, bdc/2026).
#
#   Rscript validate_rules.R           score the current rules on held-out games
#   Rscript validate_rules.R tune 60   search for better thresholds for 60 s (tuning games only)
source("validate_nhl.R") # also loads event_rules.R

cache <- "derived/bdc"
held_out <- c(3, 6, 9, 12) # every third game alphabetically, fixed before tuning
cores <- 6
skip <- "Penalty Taken" # can't be seen in tracking

par_map <- function(x, f, ...) {
  out <- parallel::mclapply(x, f, mc.cores = cores, ...)
  bad <- map_lgl(out, inherits, "try-error")
  if (any(bad)) {
    stop(out[[which(bad)[1]]])
  }
  out
}

# Labels and tracking clocks can disagree by a second or two. Per period, find the shift
# that puts the puck nearest the labelled spots, and drop periods where nothing fits.
# Uses only puck-to-label distance, never the rules.
align_labels <- function(g) {
  puck <- g$frames |>
    filter(!is.na(pu), frame %% 3 == 0) |>
    select(period, fc = clock, pu, pw)
  labels <- g$truth |>
    semi_join(g$frames, by = c("period", "clock")) |>
    filter(!is.na(u))
  fit <- map(-2:2, \(s) {
    labels |>
      mutate(lo = clock + s - 1, hi = clock + s + 1) |>
      inner_join(puck, by = join_by(period, lo <= fc, hi >= fc)) |>
      summarise(
        near = any((u - pu)^2 + (w - pw)^2 < 16),
        .by = c(period, event_id)
      ) |>
      summarise(near = mean(near), .by = period) |>
      mutate(shift = s)
  }) |>
    list_rbind() |>
    slice_max(near, n = 1, by = period, with_ties = FALSE)
  good <- filter(fit, near >= 0.6)
  g$dropped <- setdiff(fit$period, good$period)
  g$truth <- labels |>
    inner_join(good, by = "period") |>
    mutate(clock = clock + shift)
  g$periods <- good$period
  g
}

load_games <- function() {
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)
  files <- list.files(
    "bdc",
    pattern = "Events\\.csv$",
    recursive = TRUE,
    full.names = TRUE
  )
  out <- file.path(
    cache,
    str_replace(basename(files), "\\.?(-\\.)?Events\\.csv$", ".rds")
  )
  # Rebuild when the loaders change.
  old <- !file.exists(out) | file.mtime(out) < file.mtime("event_rules.R")
  if (any(old)) {
    par_map(which(old), \(k) {
      saveRDS(align_labels(load_bdc(files[k])), out[k], compress = FALSE)
    })
  }
  map(sort(out), readRDS)
}

# A tag counts only if type and team match, within 2 s and 6 m, each label used once.
score_game <- function(g, r = rules, shift = 0, tags = tag_events(g, r)) {
  p <- tags |>
    filter(period %in% g$periods) |>
    mutate(pid = row_number(), clock = clock + shift)
  m <- g$truth |>
    mutate(lo = clock - 2, hi = clock + 2) |>
    inner_join(
      select(
        p,
        pid,
        period,
        event,
        side,
        pc = clock,
        pu = u,
        pw = w,
        pid2 = id,
        detail
      ),
      by = join_by(period, event, side, lo <= pc, hi >= pc)
    ) |>
    mutate(dist = sqrt((u - pu)^2 + (w - pw)^2)) |>
    filter(dist <= 6) |>
    arrange(dist + abs(pc - clock))
  keep <- logical(nrow(m))
  seen_e <- logical(max(0, g$truth$event_id))
  seen_p <- logical(nrow(p))
  for (k in seq_len(nrow(m))) {
    if (!seen_e[m$event_id[k]] && !seen_p[m$pid[k]]) {
      keep[k] <- seen_e[m$event_id[k]] <- seen_p[m$pid[k]] <- TRUE
    }
  }
  full_join(
    count(g$truth, event, name = "labels"),
    count(p, event, name = "tags"),
    by = "event"
  ) |>
    left_join(
      m[keep, ] |>
        summarise(
          hits = n(),
          player = sum(id == pid2, na.rm = TRUE),
          detail = sum(coalesce(d2, d1) == detail, na.rm = TRUE),
          .by = event
        ),
      by = "event"
    ) |>
    mutate(across(where(is.numeric), \(x) coalesce(x, 0)), game = g$game) |>
    filter(event != skip)
}

total <- function(s) {
  s |>
    summarise(
      across(c(labels, tags, hits, player, detail), sum),
      .by = event
    ) |>
    mutate(
      recall = hits / labels,
      precision = hits / tags,
      f1 = 2 * hits / (labels + tags),
      right_player = player / hits,
      right_detail = detail / hits
    ) |>
    select(-player, -detail) |>
    arrange(event)
}

# NHL goals. The held-out games are listed by id, so downloading more never moves the split.
load_nhl_games <- function() {
  files <- sort(list.files(
    "derived/nhl",
    pattern = "^\\d+\\.rds$",
    full.names = TRUE
  ))
  if (!length(files)) {
    stop("Run get_nhl_goals.R first")
  }
  held <- str_remove(basename(files), "\\.rds$") %in%
    readLines("nhl_held_out.txt")
  list(tune = files[!held], test = files[held]) |>
    map(\(f) compact(par_map(f, load_nhl)))
}
nhl_rates <- function(games, r) {
  s <- map(games, score_nhl, r = r) |> list_rbind()
  colMeans(select(s, scorer, shot, a1, pass1, a2), na.rm = TRUE)
}

tune <- function(games, nhl, secs) {
  force(nhl) # load here, or every worker loads all the games itself
  lim <- list(
    reach = c(1.2, 4),
    min_touch = c(.03, .35),
    same_speed = c(1, 9),
    deflect = c(3, 25),
    merge_gap = c(.2, 4),
    min_control = c(.2, 1.5),
    draw_dist = c(1.5, 5),
    shot_speed = c(6, 18),
    shot_net = c(1.5, 8),
    shot_mate = c(10, 28),
    shot_zone = c(0, 10),
    pass_dist = c(1, 6),
    board_dist = c(.3, 2.5),
    entry_hold = c(.1, 2),
    play_time = c(.6, 5)
  )
  run <- function(r) {
    s <- map(games, score_game, r = r) |>
      list_rbind() |>
      total() |>
      filter(event != "Goal")
    # Half the score is labelled Big Data Cup events, half is getting NHL goals right.
    bdc <- mean(s$f1)
    nhl <- mean(nhl_rates(nhl, r)[c("shot", "pass1", "a2")])
    list(r = r, score = (bdc + nhl) / 2, bdc = bdc, nhl = nhl)
  }
  jitter <- function(r, p, sd) {
    for (n in names(lim)) {
      if (runif(1) < p) {
        r[[n]] <- min(
          max(r[[n]] + rnorm(1, 0, diff(lim[[n]]) * sd), lim[[n]][1]),
          lim[[n]][2]
        )
      }
    }
    r
  }
  save <- "derived/tuning.rds"
  pool <- if (file.exists(save)) readRDS(save) else list(run(rules))
  set.seed(length(pool))
  t0 <- Sys.time()
  while (difftime(Sys.time(), t0, units = "secs") < secs) {
    best <- pool[order(-map_dbl(pool, "score"))][seq_len(min(8, length(pool)))]
    tries <- map(seq_len(2 * cores), \(k) {
      two <- sample(best, 2, replace = TRUE)
      jitter(
        map2(two[[1]]$r, two[[2]]$r, \(x, y) if (runif(1) < .7) x else y),
        .3,
        .15
      )
    })
    pool <- c(pool, par_map(tries, run))
    saveRDS(pool, save)
  }
  best <- pool[[which.max(map_dbl(pool, "score"))]]
  cat(
    length(pool),
    "tried. Score:",
    round(pool[[1]]$score, 3),
    "->",
    round(best$score, 3),
    " BDC",
    round(pool[[1]]$bdc, 3),
    "->",
    round(best$bdc, 3),
    " NHL",
    round(pool[[1]]$nhl, 3),
    "->",
    round(best$nhl, 3),
    "\n"
  )
  print(round(unlist(best$r), 2))
}

if (sys.nframe() == 0) {
  # run as a script, not sourced
  args <- commandArgs(TRUE)
  games <- load_games()
  if (length(args)) {
    tune(
      games[-held_out],
      load_nhl_games()$tune,
      as.numeric(coalesce(args[2], "60"))
    )
  } else {
    test <- games[held_out]
    walk(games, \(g) {
      if (length(g$dropped)) {
        cat(
          "Labels don't fit tracking, skipped:",
          g$game,
          "period",
          g$dropped,
          "\n"
        )
      }
    })
    show <- \(x) {
      print(mutate(x, across(where(is.double), \(v) round(v, 2))), width = 120)
    }
    cat("\nHeld-out games:", map_chr(test, "game"), sep = "\n  ")
    cat("\n")
    show(total(list_rbind(par_map(test, score_game, r = rules))))
    cat("\nBy luck (tags shifted 37 s):\n")
    show(
      total(list_rbind(par_map(test, score_game, r = rules, shift = 37))) |>
        select(event, recall, precision, f1)
    )
    nhl <- load_nhl_games()$test
    cat(
      "\nHeld-out NHL goals (",
      sum(map_int(nhl, \(g) nrow(g$truth))),
      "from",
      length(nhl),
      "games), share right:\n"
    )
    print(round(nhl_rates(nhl, rules), 2))
    cat("\nTuning games, for comparison:\n")
    show(
      total(list_rbind(par_map(games[-held_out], score_game, r = rules))) |>
        select(event, recall, precision, f1)
    )
  }
}

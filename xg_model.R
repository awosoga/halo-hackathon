# Expected goals: the chance a shot scores, from where it was taken and the situation. Trained
# on two NHL seasons of official play-by-play (run get_nhl_goals.R first), using only things
# that can also be worked out from the HALO data.
#
#   Rscript xg_model.R      train on 2024-25, test on 2025-26, then save derived/xg_model.rds
suppressPackageStartupMessages({
  library(tidyverse)
  library(tidymodels)
})

# x is metres toward the net being attacked, y metres from the middle of the ice.
shot_inputs <- function(x, y, rebound, skaters, opponents) {
  tibble(
    distance = sqrt((27.13 - x)^2 + y^2),
    angle = atan2(abs(y), 27.13 - x) * 180 / pi, # over 90 is behind the goal line
    rebound = as.numeric(coalesce(rebound, FALSE)),
    # Line changes put extra players on the ice for a moment.
    advantage = pmin(pmax(skaters - opponents, -2), 2)
  )
}

if (sys.nframe() == 0) {
  set.seed(1)
  files <- list.files(
    "derived/nhl_seasons",
    pattern = "PBPS_WSC",
    full.names = TRUE
  )
  if (!length(files)) {
    stop("Run get_nhl_goals.R first")
  }
  # Blocked shots are left out: the NHL records where they were blocked, not taken.
  nhl <- map(files, arrow::read_parquet) |>
    list_rbind() |>
    filter(
      gameTypeId == 2,
      periodNumber < 5,
      eventTypeDescKey %in% c("goal", "shot-on-goal", "missed-shot"),
      !isEmptyNetAgainst,
      !is.na(xCoordNorm)
    )
  d <- shot_inputs(
    nhl$xCoordNorm * 0.3048,
    nhl$yCoordNorm * 0.3048,
    nhl$isRebound,
    nhl$skaterCountFor,
    nhl$skaterCountAgainst
  ) |>
    mutate(
      goal = factor(if_else(nhl$eventTypeDescKey == "goal", "yes", "no"), c("yes", "no")),
      season = nhl$seasonId
    )
  wf <- workflow(
    goal ~ distance + angle + rebound + advantage,
    boost_tree(trees = 150, tree_depth = 4, learn_rate = 0.06, min_n = 50) |>
      set_engine("xgboost", nthread = 4, tree_method = "hist") |>
      set_mode("classification")
  )
  test <- filter(d, season == max(season))
  test <- bind_cols(
    test,
    predict(fit(wf, filter(d, season < max(season))), test, type = "prob")
  )
  cat(
    "Next season's", nrow(test), "shots: ROC AUC",
    round(roc_auc(test, goal, .pred_yes)$.estimate, 3),
    " goals", sum(test$goal == "yes"),
    " expected", round(sum(test$.pred_yes)), "\n"
  )
  saveRDS(fit(wf, d), "derived/xg_model.rds")
}

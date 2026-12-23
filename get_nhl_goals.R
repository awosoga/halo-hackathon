# NHL EDGE goal replays (10 frames a second, about 12 s per goal) and official events, from the
# season files nhlscraper hosts on Hugging Face. Two large downloads per season and nothing
# from the NHL's own servers. Takes a random sample of regular-season games and saves one
# file per game in derived/nhl.
#
#   Rscript get_nhl_goals.R 600     number of games, split over 2024-25 and 2025-26
suppressPackageStartupMessages({
  library(tidyverse)
  library(arrow)
})
n_games <- as.integer(c(commandArgs(TRUE), "600")[1])
seasons <- c(20242025, 20252026)
out <- "derived/nhl"
raw <- "derived/nhl_seasons" # about 1 GB; safe to delete once this has run
walk(c(out, raw), dir.create, recursive = TRUE, showWarnings = FALSE)

# nhlscraper's replays() and wsc_play_by_plays() read the same files, but download them
# again every time and load a whole season into memory.
get_file <- function(path) {
  file <- file.path(raw, basename(path))
  if (!file.exists(file)) {
    options(timeout = 1800)
    part <- paste0(file, ".part") # so a failed download is never mistaken for a finished one
    if (download.file(nhlscraper:::.nhldb_url(path), part, mode = "wb")) {
      stop("Download failed: ", path)
    }
    file.rename(part, file)
  }
  file
}

set.seed(2027)
pool <- c(sample(2024020000 + 1:1312, 600), sample(2025020000 + 1:1312, 600))
games <- c(
  pool[seq_len(n_games %/% 2)],
  pool[600 + seq_len(n_games - n_games %/% 2)]
)

for (s in seasons) {
  ids <- games[games %/% 1e6 == s %/% 1e4]
  events <- read_parquet(get_file(sprintf(
    "data/game/pbps/wsc/NHL_PBPS_WSC_%s.parquet",
    s
  ))) |>
    filter(gameId %in% ids, periodNumber < 5) |> # 5 is the shootout
    mutate(at = as.numeric(ymd_hms(utc)))
  replays <- open_dataset(get_file(sprintf(
    "data/event/replays/NHL_REPLAYS_%s.parquet",
    s
  ))) |>
    filter(gameId %in% ids) |>
    select(-ends_with("Raw"), -ends_with("PPTId"), -ends_with("TriCode")) |>
    collect() |>
    arrange(gameId, eventId, timeStamp)
  events <- split(events, events$gameId)
  rows <- split(seq_len(nrow(replays)), replays$gameId)
  saved <- parallel::mclapply(
    intersect(names(events), names(rows)),
    \(id) {
      r <- replays[rows[[id]], ]
      r <- filter(
        r,
        eventId %in%
          events[[id]]$eventId[events[[id]]$eventTypeDescKey == "goal"]
      )
      # Each clip only uses as many player columns as it needs.
      clips <- map(split(r, r$eventId), \(x) x[, colSums(!is.na(x)) > 0])
      saveRDS(
        list(game = as.integer(id), pbp = events[[id]], replays = clips),
        file.path(out, paste0(id, ".rds"))
      )
      length(clips)
    },
    mc.cores = 4
  )
  if (!all(map_lgl(saved, is.numeric))) {
    stop("Some games failed: ", keep(saved, is.character)[[1]])
  }
  cat(s, ":", length(saved), "games,", sum(unlist(saved)), "goal replays\n")
}

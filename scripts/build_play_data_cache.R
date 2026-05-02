source("app.R", local = TRUE)

build_one <- function(league, season) {
  dat <- load_play_data(league, seasons = season, prefer_cache = FALSE)
  save_cached_play_data(dat, league, season)
  cat(
    "Cached", league, season,
    "rows:", nrow(dat),
    "teams:", length(unique(dat$team)),
    "path:", cached_play_data_path(league, season),
    "\n"
  )
}

build_one("NFL", get_latest_nfl_season())
build_one("NCAA", get_latest_cfb_season())

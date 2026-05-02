## -----------------------------------------------------------------------------
## Gridiron DNA Lab: Offensive Identity Explorer

### Package management -----------------------------------------------------

required_pkgs <- c(
  "shiny", "nflfastR", "nflreadr", "cfbfastR", "ggplot2", "dplyr",
  "tidyr", "scales", "DT", "glue", "bslib", "purrr", "grid"
)

missing <- setdiff(required_pkgs, rownames(installed.packages()))
if (length(missing) > 0) {
  stop(
    "Install missing packages before running the app: ",
    paste(missing, collapse = ", "),
    call. = FALSE
  )
}

suppressWarnings(suppressPackageStartupMessages({
  library(shiny)
  library(nflfastR)
  library(nflreadr)
  library(cfbfastR)
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(scales)
  library(DT)
  library(glue)
  library(bslib)
  library(purrr)
  library(grid)
}))

MODEL_SETTINGS_CANDIDATES <- c(
  file.path("R", "model_settings.R"),
  file.path("..", "..", "R", "model_settings.R")
)
MODEL_SETTINGS_PATH <- MODEL_SETTINGS_CANDIDATES[file.exists(MODEL_SETTINGS_CANDIDATES)][[1]]
source(MODEL_SETTINGS_PATH, local = TRUE)

### Constants --------------------------------------------------------------

TEAM_REGISTRY_CANDIDATES <- c(
  file.path("data", "team_registry.csv"),
  file.path("..", "..", "data", "team_registry.csv")
)
TEAM_REGISTRY_PATH <- if (any(file.exists(TEAM_REGISTRY_CANDIDATES))) {
  TEAM_REGISTRY_CANDIDATES[file.exists(TEAM_REGISTRY_CANDIDATES)][[1]]
} else {
  file.path("data", "team_registry.csv")
}

PLAY_DATA_CACHE_CANDIDATES <- c(
  file.path("data", "play_data"),
  file.path("..", "..", "data", "play_data")
)
PLAY_DATA_CACHE_DIR <- if (any(dir.exists(PLAY_DATA_CACHE_CANDIDATES))) {
  PLAY_DATA_CACHE_CANDIDATES[dir.exists(PLAY_DATA_CACHE_CANDIDATES)][[1]]
} else {
  file.path("data", "play_data")
}

### Team registry ----------------------------------------------------------

read_team_registry <- function(path = TEAM_REGISTRY_PATH) {
  if (!file.exists(path)) {
    stop(glue::glue("Team registry not found at {path}."), call. = FALSE)
  }

  registry <- utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    fileEncoding = "UTF-8",
    check.names = FALSE
  )

  if (!"data_team_id" %in% names(registry) && "team_id" %in% names(registry)) {
    registry <- registry %>%
      dplyr::rename(data_team_id = team_id, display_name = team_name) %>%
      dplyr::mutate(
        short_name = .data$display_name,
        abbreviation = .data$data_team_id,
        subdivision = dplyr::if_else(.data$league == "NCAA", "FBS", "NFL"),
        primary_color = "#0B1F3A",
        secondary_color = "#6EE56F",
        logo_url = ""
      )
  }

  required_cols <- c(
    "league", "data_team_id", "display_name", "short_name", "abbreviation",
    "conference", "subdivision", "primary_color", "secondary_color", "logo_url"
  )
  missing_cols <- setdiff(required_cols, names(registry))
  if (length(missing_cols) > 0) {
    stop(glue::glue("Team registry is missing columns: {paste(missing_cols, collapse = ', ')}."), call. = FALSE)
  }

  registry %>%
    dplyr::mutate(
      dplyr::across(dplyr::all_of(required_cols), as.character),
      logo_url = dplyr::coalesce(.data$logo_url, ""),
      primary_color = dplyr::if_else(.data$primary_color == "" | is.na(.data$primary_color), "#0B1F3A", .data$primary_color),
      secondary_color = dplyr::if_else(.data$secondary_color == "" | is.na(.data$secondary_color), "#6EE56F", .data$secondary_color)
    )
}

get_team_table <- function(league, registry = read_team_registry()) {
  registry %>%
    dplyr::filter(.data$league == .env$league) %>%
    dplyr::arrange(.data$display_name)
}

get_team_identity <- function(league, data_team_id, registry = read_team_registry()) {
  row <- registry %>%
    dplyr::filter(.data$league == .env$league, .data$data_team_id == .env$data_team_id) %>%
    dplyr::slice(1)
  if (nrow(row) == 0) {
    return(data.frame(
      league = league,
      data_team_id = data_team_id,
      display_name = data_team_id,
      short_name = data_team_id,
      abbreviation = data_team_id,
      conference = "",
      subdivision = "",
      primary_color = "#0B1F3A",
      secondary_color = "#6EE56F",
      logo_url = "",
      stringsAsFactors = FALSE
    ))
  }
  row
}

get_nfl_teams <- function(source = c("registry", "live")) {
  source <- match.arg(source)
  get_team_table("NFL") %>% dplyr::pull(.data$data_team_id)
}

get_ncaa_teams <- function() {
  get_team_table("NCAA") %>% dplyr::pull(.data$data_team_id)
}

get_team_choices <- function(league) {
  teams <- get_team_table(league)
  labels <- glue::glue("{teams$display_name} ({teams$abbreviation})")
  stats::setNames(teams$data_team_id, labels)
}

default_team_for_league <- function(league, choices = get_team_choices(league)) {
  values <- unname(choices)
  if (league == "NCAA" && "Tennessee" %in% values) return("Tennessee")
  if (league == "NFL" && "ARI" %in% values) return("ARI")
  values[[1]]
}

team_logo_tag <- function(identity, size = 56) {
  logo <- identity$logo_url[[1]]
  if (!is.na(logo) && nzchar(logo)) {
    return(shiny::tags$img(src = logo, class = "team-logo", style = glue::glue("width:{size}px;height:{size}px;")))
  }
  shiny::tags$div(
    class = "logo-fallback",
    style = glue::glue("width:{size}px;height:{size}px;background:{identity$primary_color[[1]]};"),
    substr(identity$abbreviation[[1]], 1, 2)
  )
}

### Season helpers ---------------------------------------------------------

get_latest_nfl_season <- function(today = Sys.Date()) {
  tryCatch(
    as.integer(nflreadr::most_recent_season()),
    error = function(e) as.integer(format(today, "%Y")) - 1L
  )
}

get_latest_cfb_season <- function(today = Sys.Date()) {
  today <- as.Date(today)
  year <- as.integer(format(today, "%Y"))
  month <- as.integer(format(today, "%m"))
  day <- as.integer(format(today, "%d"))
  calendar_latest <- if (month > 8L || (month == 8L && day >= 15L)) year else year - 1L
  min(calendar_latest, CFBFASTR_LATEST_PUBLIC_SEASON)
}

get_season_bounds <- function(league, today = Sys.Date()) {
  if (league == "NFL") return(list(min = 1999L, max = get_latest_nfl_season(today)))
  list(min = 2014L, max = get_latest_cfb_season(today))
}

clamp_season_range <- function(league, seasons, today = Sys.Date()) {
  bounds <- get_season_bounds(league, today)
  if (length(seasons) == 0 || any(is.na(seasons))) return(c(bounds$max, bounds$max))
  selected <- sort(as.integer(seasons))
  lower <- max(bounds$min, selected[[1]])
  upper <- min(bounds$max, selected[[length(selected)]])
  if (lower > upper) return(integer())
  c(lower, upper)
}

season_sequence <- function(league, seasons, today = Sys.Date()) {
  clamped <- clamp_season_range(league, seasons, today)
  if (length(clamped) == 0) return(integer())
  seq(clamped[[1]], clamped[[2]])
}

cached_seasons_for_league <- function(league, cache_dir = PLAY_DATA_CACHE_DIR) {
  if (!dir.exists(cache_dir)) return(integer())
  files <- list.files(cache_dir, pattern = sprintf("^pbp_%s_[0-9]{4}\\.rds$", league))
  if (length(files) == 0) return(integer())
  as.integer(sub(sprintf("^pbp_%s_([0-9]{4})\\.rds$", league), "\\1", files))
}

available_app_seasons <- function(league, today = Sys.Date()) {
  cached <- sort(cached_seasons_for_league(league), decreasing = TRUE)
  if (length(cached) > 0) return(cached)
  bounds <- get_season_bounds(league, today)
  sort(bounds$min:bounds$max, decreasing = TRUE)
}

### Normalization ----------------------------------------------------------

ensure_columns <- function(dat, cols, source_name) {
  missing_cols <- setdiff(cols, names(dat))
  if (length(missing_cols) > 0) {
    stop(glue::glue("{source_name} data is missing required columns: {paste(missing_cols, collapse = ', ')}."), call. = FALSE)
  }
}

flag_col <- function(dat, col) {
  if (!col %in% names(dat)) return(rep(FALSE, nrow(dat)))
  x <- dat[[col]]
  if (is.logical(x)) return(x %in% TRUE)
  if (is.numeric(x) || is.integer(x)) return(!is.na(x) & x == 1)
  tolower(as.character(x)) %in% c("1", "true", "t", "yes", "y")
}

is_flag_like <- function(x) {
  if (is.logical(x) || is.numeric(x) || is.integer(x)) return(TRUE)
  values <- unique(tolower(stats::na.omit(as.character(x))))
  length(values) > 0 && all(values %in% c("0", "1", "true", "false", "t", "f", "yes", "no", "y", "n"))
}

derive_ncaa_half_seconds <- function(pbp) {
  if (all(c("half_clock_minutes", "clock_seconds") %in% names(pbp))) {
    return(as.numeric(pbp$half_clock_minutes) * 60 + as.numeric(pbp$clock_seconds))
  }
  ensure_columns(pbp, "TimeSecsRem", "NCAA")
  total <- as.numeric(pbp$TimeSecsRem)
  if ("period" %in% names(pbp)) {
    period <- as.integer(pbp$period)
    return(dplyr::case_when(
      period %in% c(1L, 2L) ~ pmax(total - 1800, 0),
      period %in% c(3L, 4L) ~ pmax(total, 0),
      TRUE ~ total
    ))
  }
  total
}

play_type_from_text <- function(play_type) {
  play_type_clean <- toupper(as.character(play_type))
  dplyr::case_when(
    grepl("PASS|SACK|SCRAMBLE", play_type_clean) ~ "Pass",
    grepl("RUSH|RUN", play_type_clean) ~ "Rush",
    TRUE ~ "Other"
  )
}

detail_play_type_from_text <- function(play_type, play_text, is_pass, is_rush) {
  text <- toupper(paste(as.character(play_type), as.character(play_text)))
  dplyr::case_when(
    grepl("RPO|RUN PASS OPTION", text) ~ "RPO",
    grepl("PLAY ACTION", text) ~ "Play Action Pass",
    grepl("SCREEN", text) ~ "Screen",
    is_pass ~ "Pass",
    is_rush ~ "Rush",
    TRUE ~ "Other"
  )
}

field_zone <- function(yardline_100) {
  dplyr::case_when(
    yardline_100 >= 90 ~ "Own Goal",
    yardline_100 >= 60 ~ "Own 10-40",
    yardline_100 >= 50 ~ "Own 40-50",
    yardline_100 >= 30 ~ "Opp 50-30",
    yardline_100 >= 20 ~ "Opp 30-20",
    yardline_100 >= 10 ~ "Red Zone 20-10",
    TRUE ~ "Goal To Go"
  )
}

down_distance_bucket <- function(down, distance) {
  dist <- suppressWarnings(as.numeric(distance))
  dplyr::case_when(
    is.na(down) ~ "Unknown",
    down == 1 & (is.na(dist) | dist <= 10) ~ "1st & 10",
    down == 1 ~ "1st & 11+",
    down == 2 & !is.na(dist) & dist <= 5 ~ "2nd & 1-5",
    down == 2 & !is.na(dist) & dist <= 10 ~ "2nd & 6-10",
    down == 2 ~ "2nd & 11+",
    down == 3 & !is.na(dist) & dist <= 5 ~ "3rd & 1-5",
    down == 3 & !is.na(dist) & dist <= 10 ~ "3rd & 6-10",
    down == 3 ~ "3rd & 11+",
    down == 4 ~ "4th Down",
    TRUE ~ "Unknown"
  )
}

add_play_metrics <- function(dat) {
  dat %>%
    dplyr::filter(!is.na(.data$team), .data$team != "", !is.na(.data$epa), !is.na(.data$yardline_100)) %>%
    dplyr::mutate(
      is_pass = .data$play_type_general == "Pass",
      is_rush = .data$play_type_general == "Rush",
      success = as.integer(.data$epa > 0),
      explosive = as.integer((.data$epa >= 2) | (!is.na(.data$yards_gained) & .data$yards_gained >= 20)),
      turnover_sack_risk = as.integer(.data$turnover | .data$sack),
      negative = as.integer((!is.na(.data$yards_gained) & .data$yards_gained < 0) | .data$turnover | .data$sack),
      red_zone = !is.na(.data$yardline_100) & .data$yardline_100 <= 20,
      early_downs = !is.na(.data$down) & .data$down <= 2,
      third_down = !is.na(.data$down) & .data$down == 3,
      two_minute = !is.na(.data$half_seconds_remaining) & .data$half_seconds_remaining <= 120,
      other_situation = !(.data$red_zone | .data$early_downs | .data$third_down | .data$two_minute),
      field_zone = field_zone(.data$yardline_100),
      down_distance_bucket = down_distance_bucket(.data$down, .data$distance),
      situation_bucket = dplyr::case_when(
        .data$red_zone ~ "Red Zone (Inside 20)",
        .data$two_minute ~ "Two-Minute Drill",
        TRUE ~ paste(.data$down_distance_bucket, "|", .data$field_zone)
      )
    )
}

normalize_nfl_pbp <- function(pbp) {
  ensure_columns(pbp, c("season", "posteam", "epa", "yardline_100", "yards_gained", "down", "half_seconds_remaining", "pass", "rush"), "NFL")
  pass_flag <- flag_col(pbp, "pass")
  rush_flag <- flag_col(pbp, "rush")
  text <- if ("desc" %in% names(pbp)) pbp$desc else if ("play" %in% names(pbp)) pbp$play else rep("", nrow(pbp))
  play_type <- if ("play_type" %in% names(pbp)) pbp$play_type else rep("", nrow(pbp))

  data.frame(
    league = "NFL",
    season = as.integer(pbp$season),
    team = as.character(pbp$posteam),
    epa = as.numeric(pbp$epa),
    yardline_100 = as.numeric(pbp$yardline_100),
    yards_gained = as.numeric(pbp$yards_gained),
    down = as.integer(pbp$down),
    distance = if ("ydstogo" %in% names(pbp)) as.numeric(pbp$ydstogo) else NA_real_,
    half_seconds_remaining = as.numeric(pbp$half_seconds_remaining),
    play_type_general = dplyr::case_when(pass_flag ~ "Pass", rush_flag ~ "Rush", TRUE ~ "Other"),
    detailed_play_type = detail_play_type_from_text(play_type, text, pass_flag, rush_flag),
    turnover = flag_col(pbp, "turnover") | flag_col(pbp, "interception") | flag_col(pbp, "fumble_lost"),
    sack = flag_col(pbp, "sack") | grepl("SACK", toupper(as.character(play_type))),
    stringsAsFactors = FALSE
  ) %>%
    add_play_metrics()
}

normalize_ncaa_pbp <- function(pbp) {
  ensure_columns(pbp, c("season", "pos_team", "EPA", "yards_to_goal", "yards_gained", "down", "TimeSecsRem", "play_type", "offense_play"), "NCAA")
  offense_flag <- if (is_flag_like(pbp$offense_play)) flag_col(pbp, "offense_play") else rep(TRUE, nrow(pbp))
  pbp <- as.data.frame(pbp[offense_flag, , drop = FALSE])
  pass_flag <- if ("pass" %in% names(pbp)) flag_col(pbp, "pass") else play_type_from_text(pbp$play_type) == "Pass"
  rush_flag <- if ("rush" %in% names(pbp)) flag_col(pbp, "rush") else play_type_from_text(pbp$play_type) == "Rush"
  text <- if ("play_text" %in% names(pbp)) pbp$play_text else if ("play" %in% names(pbp)) pbp$play else pbp$play_type
  yds_sacked <- if ("yds_sacked" %in% names(pbp)) suppressWarnings(as.numeric(pbp$yds_sacked)) else rep(NA_real_, nrow(pbp))

  data.frame(
    league = "NCAA",
    season = as.integer(pbp$season),
    team = as.character(pbp$pos_team),
    epa = as.numeric(pbp$EPA),
    yardline_100 = as.numeric(pbp$yards_to_goal),
    yards_gained = as.numeric(pbp$yards_gained),
    down = as.integer(pbp$down),
    distance = if ("distance" %in% names(pbp)) as.numeric(pbp$distance) else NA_real_,
    half_seconds_remaining = derive_ncaa_half_seconds(pbp),
    play_type_general = dplyr::case_when(pass_flag ~ "Pass", rush_flag ~ "Rush", TRUE ~ "Other"),
    detailed_play_type = detail_play_type_from_text(pbp$play_type, text, pass_flag, rush_flag),
    turnover = flag_col(pbp, "turnover") | flag_col(pbp, "turnover_indicator") | flag_col(pbp, "turnover_vec") | flag_col(pbp, "int"),
    sack = flag_col(pbp, "sack") | flag_col(pbp, "sack_vec") | (!is.na(yds_sacked) & yds_sacked > 0),
    stringsAsFactors = FALSE
  ) %>%
    add_play_metrics()
}

filter_to_current_teams <- function(dat, league) {
  allowed <- if (league == "NFL") get_nfl_teams() else get_ncaa_teams()
  dat %>% dplyr::filter(.data$team %in% allowed)
}

cached_play_data_path <- function(league, season, cache_dir = PLAY_DATA_CACHE_DIR) {
  file.path(cache_dir, sprintf("pbp_%s_%s.rds", league, as.integer(season)))
}

load_cached_play_data <- function(league, seasons, cache_dir = PLAY_DATA_CACHE_DIR) {
  paths <- vapply(seasons, function(season) cached_play_data_path(league, season, cache_dir), character(1))
  if (!all(file.exists(paths))) return(NULL)
  dplyr::bind_rows(lapply(paths, readRDS))
}

save_cached_play_data <- function(dat, league, season, cache_dir = PLAY_DATA_CACHE_DIR) {
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
  saveRDS(dat, cached_play_data_path(league, season, cache_dir), compress = "xz")
  invisible(dat)
}

download_play_data <- function(league, seasons) {
  if (league == "NFL") {
    nflfastR::load_pbp(seasons) %>% normalize_nfl_pbp() %>% filter_to_current_teams("NFL")
  } else {
    cfbfastR::load_cfb_pbp(seasons = seasons) %>% normalize_ncaa_pbp() %>% filter_to_current_teams("NCAA")
  }
}

load_play_data <- function(league, team = NULL, seasons, prefer_cache = TRUE) {
  seasons <- season_sequence(league, seasons)
  shiny::validate(shiny::need(length(seasons) > 0, glue::glue("No {league} seasons are available for that selection.")))

  dat <- if (isTRUE(prefer_cache)) load_cached_play_data(league, seasons) else NULL
  if (is.null(dat)) {
    dat <- download_play_data(league, seasons)
  }

  if (!is.null(team) && length(team) > 0) dat <- dat %>% dplyr::filter(.data$team %in% .env$team)
  dat
}

### Quantitative summaries -------------------------------------------------

safe_ratio <- function(numerator, denominator) {
  ifelse(is.na(denominator) | denominator == 0, NA_real_, numerator / denominator)
}

mean_or_na <- function(x) {
  if (length(x) == 0 || all(is.na(x))) return(NA_real_)
  mean(x, na.rm = TRUE)
}

selected_situation_label <- function(situations) {
  if (length(situations) == 0 || "All Situations" %in% situations || "All" %in% situations) return("All Situations")
  if (length(situations) > 1) return("Multiple Situations")
  situations[[1]]
}

situation_definition <- function(situations) {
  label <- selected_situation_label(situations)
  if (label %in% names(SITUATION_DEFINITIONS)) return(unname(SITUATION_DEFINITIONS[[label]]))
  "Selected situation filter."
}

visible_situation_rows <- function(situations) {
  label <- selected_situation_label(situations)
  if (label == "All Situations" || label == "Multiple Situations") return(SITUATION_ROW_LEVELS)
  intersect(SITUATION_ROW_LEVELS, label)
}

filter_situations <- function(dat, situations) {
  if (length(situations) == 0) return(dat[0, , drop = FALSE])
  if ("All Situations" %in% situations || "All" %in% situations) return(dat)
  flags <- unname(SITUATION_FLAG_MAP[intersect(names(SITUATION_FLAG_MAP), situations)])
  if (length(flags) == 0) return(dat[0, , drop = FALSE])
  keep <- rep(FALSE, nrow(dat))
  for (flag in flags) keep <- keep | (dat[[flag]] %in% TRUE)
  dat[keep, , drop = FALSE]
}

expand_situations <- function(dat, situations = SITUATION_CHOICES[-1]) {
  if (nrow(dat) == 0) {
    dat$situation <- character()
    return(dat)
  }
  wanted <- if ("All Situations" %in% situations || "All" %in% situations) names(SITUATION_FLAG_MAP) else situations
  dat %>%
    dplyr::mutate(.row_id = dplyr::row_number()) %>%
    tidyr::pivot_longer(cols = dplyr::all_of(unname(SITUATION_FLAG_MAP)), names_to = "situation_flag", values_to = "in_situation") %>%
    dplyr::filter(.data$in_situation) %>%
    dplyr::mutate(situation = names(SITUATION_FLAG_MAP)[match(.data$situation_flag, unname(SITUATION_FLAG_MAP))]) %>%
    dplyr::filter(.data$situation %in% wanted) %>%
    dplyr::select(-dplyr::all_of(c(".row_id", "situation_flag", "in_situation")))
}

add_situation_detail_bucket <- function(dat, situations = "All Situations") {
  label <- selected_situation_label(situations)
  if (nrow(dat) == 0) {
    dat$situation_bucket <- character()
    return(dat)
  }
  required_cols <- c("red_zone", "third_down", "two_minute", "other_situation", "down_distance_bucket", "field_zone")
  if (length(setdiff(required_cols, names(dat))) > 0) {
    if ("situation_bucket" %in% names(dat)) return(dat)
    stop("Situation detail buckets require normalized situation columns.", call. = FALSE)
  }

  dat %>%
    dplyr::mutate(
      situation_bucket = dplyr::case_when(
        label == "Third Down" ~ paste(.data$down_distance_bucket, "|", .data$field_zone),
        label == "Two-Minute Drill" ~ paste("Two-Minute", "|", .data$down_distance_bucket, "|", .data$field_zone),
        label == "Other" ~ paste("Other", "|", .data$down_distance_bucket, "|", .data$field_zone),
        label == "Red Zone" ~ paste("Red Zone", "|", .data$down_distance_bucket),
        label == "Early Downs" ~ paste(.data$down_distance_bucket, "|", .data$field_zone),
        .data$red_zone ~ paste("Red Zone", "|", .data$down_distance_bucket),
        .data$third_down ~ paste(.data$down_distance_bucket, "|", .data$field_zone),
        .data$two_minute ~ paste("Two-Minute", "|", .data$down_distance_bucket, "|", .data$field_zone),
        .data$other_situation ~ paste("Other", "|", .data$down_distance_bucket, "|", .data$field_zone),
        TRUE ~ paste(.data$down_distance_bucket, "|", .data$field_zone)
      )
    )
}

compute_team_metrics <- function(dat) {
  if (nrow(dat) == 0) {
    return(data.frame(team = character(), plays = integer(), epa = numeric(), success = numeric(), explosive = numeric(), negative = numeric(), pass_rate = numeric(), turnover_sack_risk = numeric(), pass_rush_plays = integer()))
  }
  dat %>%
    dplyr::group_by(.data$team) %>%
    dplyr::summarise(
      plays = dplyr::n(),
      epa = mean(.data$epa, na.rm = TRUE),
      success = mean(.data$success, na.rm = TRUE),
      explosive = mean(.data$explosive, na.rm = TRUE),
      negative = mean(.data$negative, na.rm = TRUE),
      pass_rate = safe_ratio(sum(.data$is_pass, na.rm = TRUE), sum(.data$is_pass | .data$is_rush, na.rm = TRUE)),
      turnover_sack_risk = mean(.data$turnover_sack_risk, na.rm = TRUE),
      pass_rush_plays = sum(.data$is_pass | .data$is_rush, na.rm = TRUE),
      .groups = "drop"
    )
}

add_metric_percentiles <- function(metrics_df, metric_directions = METRIC_DIRECTIONS) {
  for (metric in names(metric_directions)) {
    pct_col <- paste0(metric, "_percentile")
    rank_col <- paste0(metric, "_rank")
    values <- metrics_df[[metric]]
    valid_n <- sum(!is.na(values))
    if (nrow(metrics_df) < 2 || valid_n < 2) {
      metrics_df[[pct_col]] <- NA_real_
      metrics_df[[rank_col]] <- NA_real_
      next
    }
    rank_values <- if (metric_directions[[metric]] == "lower") -values else values
    pct_ranks <- rank(rank_values, ties.method = "average", na.last = "keep")
    rank_values_for_rank <- if (metric_directions[[metric]] == "lower") values else -values
    ranks <- rank(rank_values_for_rank, ties.method = "average", na.last = "keep")
    metrics_df[[pct_col]] <- 100 * (pct_ranks - 1) / (valid_n - 1)
    metrics_df[[rank_col]] <- ranks
  }
  metrics_df
}

qualify_peer_metrics <- function(metrics_df, min_plays = 1) {
  min_plays <- max(1L, as.integer(min_plays))
  metrics_df %>% dplyr::filter(.data$plays >= .env$min_plays)
}

selected_team_metrics <- function(dat, selected_team, situations) {
  compute_team_metrics(filter_situations(dat, situations)) %>%
    add_metric_percentiles() %>%
    dplyr::filter(.data$team == selected_team)
}

situation_summary <- function(team_dat, peer_dat, selected_team, situations, min_plays = DEFAULT_MIN_PLAYS) {
  label <- selected_situation_label(situations)
  filtered_team <- filter_situations(team_dat, situations)
  filtered_peer <- filter_situations(peer_dat, situations)

  raw_row <- compute_team_metrics(filtered_team)
  peer_metrics <- compute_team_metrics(filtered_peer) %>%
    qualify_peer_metrics(min_plays) %>%
    add_metric_percentiles()
  peer_row <- peer_metrics %>% dplyr::filter(.data$team == .env$selected_team)

  if (nrow(raw_row) == 0) {
    return(data.frame(
      situation = label,
      definition = situation_definition(situations),
      is_valid = FALSE,
      message = "No plays match this situation filter for the selected team.",
      plays = 0L,
      peer_count = nrow(peer_metrics),
      epa = NA_real_,
      success = NA_real_,
      explosive = NA_real_,
      negative = NA_real_,
      pass_rate = NA_real_,
      epa_percentile = NA_real_,
      epa_rank = NA_real_,
      success_percentile = NA_real_,
      explosive_percentile = NA_real_,
      negative_percentile = NA_real_,
      pass_rate_percentile = NA_real_,
      stringsAsFactors = FALSE
    ))
  }

  with_pct <- raw_row
  for (col in grep("_(percentile|rank)$", names(peer_metrics), value = TRUE)) {
    with_pct[[col]] <- if (nrow(peer_row) == 1) peer_row[[col]] else NA_real_
  }

  data.frame(
    situation = label,
    definition = situation_definition(situations),
    is_valid = raw_row$plays[[1]] >= min_plays,
    message = if (raw_row$plays[[1]] >= min_plays) "" else glue::glue("Only {raw_row$plays[[1]]} plays match this filter; percentiles require at least {min_plays}."),
    plays = raw_row$plays[[1]],
    peer_count = nrow(peer_metrics),
    epa = raw_row$epa[[1]],
    success = raw_row$success[[1]],
    explosive = raw_row$explosive[[1]],
    negative = raw_row$negative[[1]],
    pass_rate = raw_row$pass_rate[[1]],
    epa_percentile = with_pct$epa_percentile[[1]],
    epa_rank = with_pct$epa_rank[[1]],
    success_percentile = with_pct$success_percentile[[1]],
    explosive_percentile = with_pct$explosive_percentile[[1]],
    negative_percentile = with_pct$negative_percentile[[1]],
    pass_rate_percentile = with_pct$pass_rate_percentile[[1]],
    stringsAsFactors = FALSE
  )
}

summarise_heatmap <- function(dat, situations = "All Situations", yard_bin_size = 5, min_plays = 30) {
  rows <- visible_situation_rows(situations)
  bins <- seq(0, 100 - yard_bin_size, by = yard_bin_size)
  base_grid <- expand.grid(
    yard_bin_start = bins,
    situation = factor(rows, levels = SITUATION_ROW_LEVELS),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  ) %>%
    dplyr::mutate(
      yard_bin_mid = .data$yard_bin_start + yard_bin_size / 2,
      yard_bin_width = yard_bin_size
    )

  summary <- expand_situations(dat, situations) %>%
    dplyr::mutate(
      field_x = pmin(100, pmax(0, 100 - .data$yardline_100)),
      yard_bin_start = pmin(100 - yard_bin_size, floor(.data$field_x / yard_bin_size) * yard_bin_size),
      yard_bin_mid = .data$yard_bin_start + yard_bin_size / 2,
      situation = factor(.data$situation, levels = SITUATION_ROW_LEVELS)
    ) %>%
    dplyr::group_by(.data$yard_bin_start, .data$yard_bin_mid, .data$situation) %>%
    dplyr::summarise(
      n_plays = dplyr::n(),
      epa = mean(.data$epa, na.rm = TRUE),
      success = mean(.data$success, na.rm = TRUE),
      explosive = mean(.data$explosive, na.rm = TRUE),
      negative = mean(.data$negative, na.rm = TRUE),
      pass_rate = safe_ratio(sum(.data$is_pass, na.rm = TRUE), sum(.data$is_pass | .data$is_rush, na.rm = TRUE)),
      turnover_sack_risk = mean(.data$turnover_sack_risk, na.rm = TRUE),
      .groups = "drop"
    )

  base_grid %>%
    dplyr::left_join(summary, by = c("yard_bin_start", "yard_bin_mid", "situation")) %>%
    dplyr::mutate(
      n_plays = dplyr::coalesce(.data$n_plays, 0L),
      insufficient = .data$n_plays < min_plays
    )
}

top_situations <- function(dat, min_plays = 30, n = 10, situations = "All Situations") {
  add_situation_detail_bucket(dat, situations) %>%
    dplyr::filter(!is.na(.data$situation_bucket), .data$situation_bucket != "Unknown") %>%
    dplyr::group_by(.data$situation_bucket) %>%
    dplyr::summarise(
      Plays = dplyr::n(),
      `EPA / Play` = mean(.data$epa, na.rm = TRUE),
      `Success Rate` = mean(.data$success, na.rm = TRUE),
      `Explosive Play %` = mean(.data$explosive, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::filter(.data$Plays >= min_plays) %>%
    dplyr::arrange(dplyr::desc(.data$`EPA / Play`)) %>%
    dplyr::slice_head(n = n)
}

detailed_play_type_summary <- function(dat) {
  levels <- c("Pass", "Rush", "Screen", "Play Action Pass", "RPO")
  dat %>%
    dplyr::filter(.data$detailed_play_type %in% levels) %>%
    dplyr::group_by(.data$detailed_play_type) %>%
    dplyr::summarise(plays = dplyr::n(), epa = mean(.data$epa, na.rm = TRUE), .groups = "drop") %>%
    dplyr::right_join(data.frame(detailed_play_type = levels), by = "detailed_play_type") %>%
    dplyr::mutate(plays = dplyr::coalesce(.data$plays, 0L), epa = dplyr::if_else(is.na(.data$epa), 0, .data$epa))
}

fit_pass_rate_frontier <- function(peer_metrics) {
  df <- peer_metrics %>%
    dplyr::filter(!is.na(.data$pass_rate), !is.na(.data$epa), .data$plays > 0)

  if (nrow(df) < 3 || dplyr::n_distinct(round(df$pass_rate, 3)) < 3) {
    return(list(optimal_rate = 0.60, peak_epa = 0, curvature = 1.8, is_valid = FALSE))
  }

  if (nrow(df) < 6 || dplyr::n_distinct(round(df$pass_rate, 3)) < 4) {
    opt <- stats::weighted.mean(df$pass_rate, pmax(df$plays, 1), na.rm = TRUE)
    peak <- max(df$epa, na.rm = TRUE)
    curvature <- 1.8
  } else {
    fit <- stats::lm(epa ~ pass_rate + I(pass_rate^2), data = df, weights = sqrt(pmax(df$plays, 1)))
    coefs <- stats::coef(fit)
    grid <- seq(0.20, 0.85, by = 0.01)
    pred <- as.numeric(stats::predict(fit, newdata = data.frame(pass_rate = grid)))
    if (is.na(coefs[[3]]) || coefs[[3]] >= 0 || which.max(pred) %in% c(1, length(pred))) {
      top <- df %>% dplyr::slice_max(.data$epa, n = max(3, ceiling(nrow(df) * 0.15)), with_ties = FALSE)
      opt <- stats::weighted.mean(top$pass_rate, pmax(top$plays, 1), na.rm = TRUE)
      peak <- stats::weighted.mean(top$epa, pmax(top$plays, 1), na.rm = TRUE)
      curvature <- max(1.5, stats::sd(df$epa, na.rm = TRUE) / max(stats::var(df$pass_rate, na.rm = TRUE), 0.01))
    } else {
      opt <- min(0.85, max(0.20, -coefs[[2]] / (2 * coefs[[3]])))
      peak <- as.numeric(stats::predict(fit, newdata = data.frame(pass_rate = opt)))
      curvature <- abs(coefs[[3]])
    }
  }

  if (!is.finite(opt) || !is.finite(peak) || !is.finite(curvature)) {
    return(list(optimal_rate = 0.60, peak_epa = 0, curvature = 1.8, is_valid = FALSE))
  }

  list(optimal_rate = opt, peak_epa = peak, curvature = curvature, is_valid = TRUE)
}

predict_frontier_epa <- function(frontier, pass_rate) {
  rate <- pmin(0.90, pmax(0.10, pass_rate))
  frontier$peak_epa - frontier$curvature * (rate - frontier$optimal_rate)^2
}

simulate_pass_rate_projection <- function(team_dat, peer_dat, selected_team, new_pass_rate, situations = "All Situations", min_plays = DEFAULT_MIN_PLAYS) {
  team_filtered <- filter_situations(team_dat, situations)
  peer_filtered <- filter_situations(peer_dat, situations)
  metrics <- compute_team_metrics(peer_filtered) %>%
    qualify_peer_metrics(min_plays)
  team_metrics <- compute_team_metrics(team_filtered)
  if (nrow(team_metrics) != 1 || is.na(team_metrics$pass_rate)) {
    return(list(is_valid = FALSE, message = "Simulation requires pass and rush samples for the selected team.", current = NA_real_, projected = NA_real_, delta = NA_real_))
  }
  if (team_metrics$plays[[1]] < min_plays) {
    return(list(is_valid = FALSE, message = glue::glue("Simulation requires at least {min_plays} selected-situation plays for the team."), current = NA_real_, projected = NA_real_, delta = NA_real_))
  }
  if (nrow(metrics) < 3) {
    return(list(is_valid = FALSE, message = glue::glue("Simulation requires at least three peer teams meeting the {min_plays}-play threshold."), current = NA_real_, projected = NA_real_, delta = NA_real_))
  }

  identity <- team_filtered %>%
    dplyr::filter(.data$is_pass | .data$is_rush) %>%
    dplyr::group_by(.data$play_type_general) %>%
    dplyr::summarise(epa = mean(.data$epa, na.rm = TRUE), n = dplyr::n(), .groups = "drop")
  if (!all(c("Pass", "Rush") %in% identity$play_type_general)) {
    return(list(is_valid = FALSE, message = "Simulation requires at least one pass and one rush.", current = NA_real_, projected = NA_real_, delta = NA_real_))
  }

  new_pass_rate <- pmin(0.90, pmax(0.10, as.numeric(new_pass_rate)))
  current_rate <- team_metrics$pass_rate[[1]]
  frontier <- fit_pass_rate_frontier(metrics)
  if (!isTRUE(frontier$is_valid)) {
    return(list(is_valid = FALSE, message = "Simulation frontier is unavailable for this peer sample.", current = NA_real_, projected = NA_real_, delta = NA_real_))
  }
  pass_epa <- identity$epa[identity$play_type_general == "Pass"][[1]]
  rush_epa <- identity$epa[identity$play_type_general == "Rush"][[1]]
  blend_delta <- (new_pass_rate - current_rate) * (pass_epa - rush_epa)
  frontier_delta <- predict_frontier_epa(frontier, new_pass_rate) - predict_frontier_epa(frontier, current_rate)
  penalty_at <- function(rate) {
    1.15 * (rate - current_rate)^2 + 1.75 * max(0, rate - frontier$optimal_rate)^2
  }
  volume_penalty_delta <- penalty_at(new_pass_rate) - penalty_at(current_rate)
  projected_epa <- team_metrics$epa[[1]] + 0.65 * frontier_delta + 0.20 * blend_delta - volume_penalty_delta
  projected_success <- pmin(0.99, pmax(0.01, team_metrics$success[[1]] + 0.18 * (projected_epa - team_metrics$epa[[1]])))
  projected_explosive <- pmin(0.99, pmax(0.01, team_metrics$explosive[[1]] + 0.12 * (projected_epa - team_metrics$epa[[1]])))

  list(
    is_valid = TRUE,
    message = NA_character_,
    current = team_metrics$epa[[1]],
    projected = projected_epa,
    delta = projected_epa - team_metrics$epa[[1]],
    current_pass_rate = current_rate,
    new_pass_rate = new_pass_rate,
    current_success = team_metrics$success[[1]],
    projected_success = projected_success,
    current_explosive = team_metrics$explosive[[1]],
    projected_explosive = projected_explosive,
    optimal_rate = frontier$optimal_rate,
    frontier = frontier
  )
}

simulate_epa_change <- function(identity_df, new_pass_rate) {
  pass_row <- identity_df %>% dplyr::filter(.data$play_type_general == "Pass")
  rush_row <- identity_df %>% dplyr::filter(.data$play_type_general == "Rush")
  if (nrow(pass_row) != 1 || nrow(rush_row) != 1 || pass_row$n <= 0 || rush_row$n <= 0) {
    return(list(baseline_epa = NA_real_, new_epa = NA_real_, delta = NA_real_, is_valid = FALSE, message = "Simulation requires at least one pass and one rush."))
  }
  current_pass_rate <- pass_row$n / (pass_row$n + rush_row$n)
  baseline <- current_pass_rate * pass_row$epa + (1 - current_pass_rate) * rush_row$epa
  naive <- new_pass_rate * pass_row$epa + (1 - new_pass_rate) * rush_row$epa
  penalty <- 0.85 * (new_pass_rate - current_pass_rate)^2
  list(baseline_epa = baseline, new_epa = naive - penalty, delta = naive - penalty - baseline, is_valid = TRUE, message = NA_character_)
}

dna_insight_text <- function(team_identity, team_metrics, top_tbl, sim) {
  if (nrow(team_metrics) == 0) return("Load data to generate a team DNA insight.")
  strengths <- c(
    "EPA per play" = team_metrics$epa_percentile,
    "success rate" = team_metrics$success_percentile,
    "explosive play rate" = team_metrics$explosive_percentile,
    "ball-security profile" = team_metrics$turnover_sack_risk_percentile,
    "pass-rate tendency" = team_metrics$pass_rate_percentile
  )
  best <- names(strengths)[which.max(strengths)]
  weak <- names(strengths)[which.min(strengths)]
  top_sit <- if (nrow(top_tbl) > 0) top_tbl$situation_bucket[[1]] else "its best-qualified situations"
  sim_text <- if (isTRUE(sim$is_valid)) {
    glue::glue("The pass-rate frontier points to an efficient range near {scales::percent(sim$optimal_rate, accuracy = 1)}.")
  } else {
    "The pass-rate frontier needs more pass/rush samples."
  }
  glue::glue("{team_identity$display_name[[1]]} grades strongest in {best}, with the most value showing in {top_sit}. The lowest relative marker is {weak}. {sim_text}")
}

### Plot builders ----------------------------------------------------------

plot_field_heatmap <- function(df, metric) {
  if (!metric %in% names(df)) stop(glue::glue("Heatmap metric not found: {metric}."), call. = FALSE)
  yard_breaks <- seq(0, 100, by = 10)
  yard_labels <- c("Own Goal", "10", "20", "30", "40", "50", "40", "30", "20", "10", "Opp Goal")
  situation_levels <- intersect(SITUATION_ROW_LEVELS, unique(as.character(df$situation)))
  if (length(situation_levels) == 0) situation_levels <- SITUATION_ROW_LEVELS
  df <- df %>%
    dplyr::mutate(
      value = .data[[metric]],
      display_value = dplyr::if_else(.data$insufficient, NA_real_, .data$value)
    )
  midpoint <- if (all(is.na(df$value))) 0 else stats::median(df$value, na.rm = TRUE)

  ggplot2::ggplot(df, ggplot2::aes(x = .data$yard_bin_mid, y = .data$situation, fill = .data$display_value)) +
    ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf, fill = "#2f7d32", alpha = 0.18) +
    ggplot2::geom_tile(ggplot2::aes(width = .data$yard_bin_width), height = 0.86, color = "white", linewidth = 0.25) +
    ggplot2::geom_tile(data = df[df$insufficient, ], ggplot2::aes(width = .data$yard_bin_width), height = 0.86, fill = "grey88", alpha = 0.75, color = "white", linewidth = 0.25) +
    ggplot2::geom_vline(xintercept = yard_breaks, color = "white", linewidth = 0.28, alpha = 0.85) +
    ggplot2::scale_fill_gradient2(low = "#f7352b", mid = "white", high = "#0053bf", midpoint = midpoint, na.value = "grey88") +
    ggplot2::scale_x_continuous(breaks = yard_breaks, labels = yard_labels, expand = ggplot2::expansion(mult = c(0.01, 0.01))) +
    ggplot2::scale_y_discrete(limits = rev(situation_levels), drop = FALSE) +
    ggplot2::coord_cartesian(xlim = c(0, 100), clip = "off") +
    ggplot2::labs(x = "YARD LINE", y = NULL, fill = METRIC_LABELS[[metric]]) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      legend.position = "right",
      axis.text.x = ggplot2::element_text(size = 8.5, margin = ggplot2::margin(t = 4)),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 8)),
      plot.margin = ggplot2::margin(8, 12, 8, 8)
    )
}

plot_identity_bars <- function(team_metric_row) {
  df <- data.frame(
    metric = factor(
      c("EPA per Play", "Success Rate", "Explosive Play %", "Negative Avoidance", "Pass Rate Tendency"),
      levels = rev(c("EPA per Play", "Success Rate", "Explosive Play %", "Negative Avoidance", "Pass Rate Tendency"))
    ),
    percentile = c(
      team_metric_row$epa_percentile,
      team_metric_row$success_percentile,
      team_metric_row$explosive_percentile,
      team_metric_row$negative_percentile,
      team_metric_row$pass_rate_percentile
    )
  )

  ggplot2::ggplot(df, ggplot2::aes(x = .data$percentile, y = .data$metric, fill = .data$percentile)) +
    ggplot2::geom_col(width = 0.55) +
    ggplot2::geom_text(ggplot2::aes(label = ordinal(.data$percentile)), hjust = -0.08, size = 3.4, color = "#064f1d") +
    ggplot2::scale_x_continuous(limits = c(0, 105), labels = function(x) paste0(x, "%")) +
    ggplot2::scale_fill_gradient(low = "#f5bf00", high = "#178b34", guide = "none") +
    ggplot2::labs(x = "PERCENTILE (QUALITY-ADJUSTED; NEGATIVE IS LOWER-BETTER)", y = NULL) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

plot_frontier_chart <- function(peer_metrics, sim, selected_team, identity) {
  curve <- data.frame(pass_rate = seq(0.20, 0.85, by = 0.01))
  curve$epa <- predict_frontier_epa(sim$frontier, curve$pass_rate)
  team_row <- peer_metrics %>% dplyr::filter(.data$team == .env$selected_team)

  ggplot2::ggplot(peer_metrics, ggplot2::aes(x = .data$pass_rate, y = .data$epa)) +
    ggplot2::geom_point(color = "#b7bdc5", alpha = 0.75, size = 2) +
    ggplot2::geom_line(data = curve, ggplot2::aes(x = .data$pass_rate, y = .data$epa), color = "#188b34", linewidth = 1) +
    ggplot2::geom_point(data = team_row, color = identity$primary_color[[1]], size = 4) +
    ggplot2::annotate("text", x = team_row$pass_rate, y = team_row$epa, label = identity$abbreviation[[1]], vjust = -1, fontface = "bold", color = identity$primary_color[[1]]) +
    ggplot2::scale_x_continuous(labels = scales::percent) +
    ggplot2::coord_cartesian(xlim = c(0.20, 0.85)) +
    ggplot2::labs(x = "PASS RATE (%)", y = "EPA PER PLAY") +
    ggplot2::theme_minimal(base_size = 11)
}

plot_play_type_chart <- function(summary_df, identity) {
  ggplot2::ggplot(summary_df, ggplot2::aes(x = .data$epa, y = stats::reorder(.data$detailed_play_type, .data$epa), fill = .data$detailed_play_type)) +
    ggplot2::geom_col(width = 0.58) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#8b95a1") +
    ggplot2::geom_text(ggplot2::aes(label = fmt_num(.data$epa, 2)), hjust = dplyr::if_else(summary_df$epa >= 0, -0.1, 1.1), size = 3) +
    ggplot2::scale_fill_manual(values = c("Pass" = "#1f63c6", "Rush" = "#ff8200", "Screen" = "#1fa74b", "Play Action Pass" = "#725ac1", "RPO" = identity$primary_color[[1]]), guide = "none") +
    ggplot2::labs(x = "EPA PER PLAY", y = NULL) +
    ggplot2::theme_minimal(base_size = 11)
}

### UI helpers -------------------------------------------------------------

fmt_pct <- function(x, accuracy = 0.1) ifelse(is.na(x), "NA", scales::percent(x, accuracy = accuracy))
fmt_num <- function(x, digits = 2) ifelse(is.na(x), "NA", formatC(x, format = "f", digits = digits))
ordinal <- function(x) {
  ifelse(is.na(x), "NA", paste0(round(x), dplyr::case_when(
    round(x) %% 100 %in% 11:13 ~ "th",
    round(x) %% 10 == 1 ~ "st",
    round(x) %% 10 == 2 ~ "nd",
    round(x) %% 10 == 3 ~ "rd",
    TRUE ~ "th"
  )))
}

kpi_card <- function(label, value, pct, n, icon_class = "kpi-blue", percentile_label = "percentile", note = NULL) {
  shiny::tags$div(
    class = "kpi-card",
    shiny::tags$div(class = paste("kpi-icon", icon_class), substr(label, 1, 1)),
    shiny::tags$div(class = "kpi-label", label),
    shiny::tags$div(class = "kpi-value", value),
    shiny::tags$div(class = "kpi-percentile", glue::glue("{ordinal(pct)} {percentile_label}")),
    shiny::tags$div(class = "kpi-sample", glue::glue("(n = {scales::comma(n)} plays)")),
    shiny::tags$div(class = "kpi-note", note)
  )
}

simple_metric_table <- function(rows) {
  shiny::tags$table(
    class = "simple-table",
    shiny::tags$thead(shiny::tags$tr(lapply(names(rows), shiny::tags$th))),
    shiny::tags$tbody(
      do.call(
        shiny::tagList,
        lapply(seq_len(nrow(rows)), function(i) {
          shiny::tags$tr(lapply(rows[i, , drop = FALSE], shiny::tags$td))
        })
      )
    )
  )
}

fmt_rank <- function(rank, peers) {
  if (is.na(rank) || is.na(peers) || peers < 1) return("NA")
  glue::glue("#{round(rank, 1)} of {peers}")
}

app_css <- "
body { background:#f5f7fb; color:#07101f; }
.dashboard-shell { display:grid; grid-template-columns: 320px 1fr; min-height:100vh; }
.sidebar { background:linear-gradient(160deg,#06111f,#07192d 55%,#04101e); color:white; padding:24px 18px; }
.brand { display:flex; align-items:center; gap:12px; margin-bottom:24px; }
.brand-ball { width:50px;height:34px;border:2px solid #fff;border-radius:50%;position:relative;transform:rotate(-28deg);flex:0 0 auto;box-shadow:inset 0 0 0 1px rgba(255,255,255,.25); }
.brand-ball::before { content:''; position:absolute; left:10px; right:10px; top:15px; height:2px; background:#fff; border-radius:2px; }
.brand-ball::after { content:''; position:absolute; left:23px; top:7px; width:2px; height:18px; background:#fff; border-radius:2px; box-shadow:-6px 5px 0 -1px #fff,6px -5px 0 -1px #fff; }
.brand-title { font-size:25px; font-weight:800; line-height:1; letter-spacing:.4px; }
.brand-title span { color:#72e36f; }
.brand-sub { font-size:12px; letter-spacing:2px; color:#d7e1ef; margin-top:5px; }
.side-panel { border:1px solid rgba(255,255,255,.25); border-radius:8px; padding:16px; margin-bottom:16px; background:rgba(255,255,255,.03); }
.side-panel h3 { color:#7df071; font-size:15px; font-weight:800; margin:0 0 14px; }
.sidebar label { color:#f3f7ff; font-weight:700; font-size:13px; }
.sidebar .selectize-input, .sidebar .form-control { background:#101c2d!important; color:#fff!important; border:1px solid rgba(255,255,255,.35)!important; border-radius:7px; }
.sidebar .irs--shiny .irs-bar, .sidebar .irs--shiny .irs-single { background:#77e36d; border-color:#77e36d; }
.refresh-btn { width:100%; margin-top:8px; background:#72e36f!important; color:#051322!important; border:0!important; font-weight:900!important; border-radius:7px!important; }
.refresh-note { color:#c9d5e4; font-size:12px; line-height:1.35; margin-top:8px; }
.loading-banner { display:none; position:fixed; top:12px; left:50%; transform:translateX(-50%); z-index:9999; align-items:center; gap:10px; background:#07192d; color:#fff; border:1px solid rgba(255,255,255,.25); box-shadow:0 8px 28px rgba(0,0,0,.24); border-radius:8px; padding:10px 14px; font-size:13px; font-weight:800; }
.loading-spinner { width:16px; height:16px; border:3px solid rgba(255,255,255,.35); border-top-color:#72e36f; border-radius:50%; animation:spin .8s linear infinite; }
.shiny-busy .loading-banner { display:flex; }
@keyframes spin { to { transform:rotate(360deg); } }
.shiny-disconnected-overlay { background:rgba(5,14,28,.84)!important; backdrop-filter:blur(2px); }
.shiny-disconnected-overlay::before { content:'Connection paused. Refresh this browser tab, or restart the local app if this message stays visible.'; position:fixed; top:50%; left:50%; transform:translate(-50%,-50%); max-width:420px; padding:18px 22px; border-radius:8px; background:#07192d; color:#fff; border:1px solid rgba(255,255,255,.25); box-shadow:0 16px 42px rgba(0,0,0,.32); font-size:15px; font-weight:800; line-height:1.35; text-align:center; }
.about-copy { color:#d6deea; font-size:14px; line-height:1.45; }
.main { padding:14px 18px 24px; }
.topbar { display:flex; justify-content:space-between; align-items:center; margin-bottom:8px; }
.team-title { display:flex; align-items:center; gap:14px; }
.team-logo { object-fit:contain; }
.logo-fallback { display:flex;align-items:center;justify-content:center;color:white;border-radius:8px;font-weight:800; }
.team-name { font-weight:900; font-size:28px; text-transform:uppercase; }
.team-meta { font-size:14px; color:#4d596a; }
.source-card { border:1px solid #d7dee8; border-radius:8px; padding:10px 14px; background:#fff; font-size:13px; color:#536071; }
.card { background:#fff; border:1px solid #d7dee8; border-radius:8px; box-shadow:0 1px 4px rgba(9,20,40,.06); }
.kpi-grid { display:grid; grid-template-columns: repeat(5, minmax(120px,1fr)) 1.35fr; gap:0; margin-bottom:12px; overflow:hidden; }
.kpi-card { padding:18px 14px; border-right:1px solid #d7dee8; min-height:120px; }
.kpi-icon { width:34px;height:34px;border-radius:12px;display:flex;align-items:center;justify-content:center;font-weight:900;margin-bottom:7px; }
.kpi-blue{background:#e4e9ff;color:#1b35d2}.kpi-green{background:#def4e2;color:#118331}.kpi-mint{background:#d9f4ef;color:#096b77}.kpi-red{background:#ffe4de;color:#e53623}.kpi-yellow{background:#fff1bd;color:#986b00}
.kpi-label { font-size:13px; font-weight:800; }
.kpi-value { font-size:29px; font-weight:900; margin-top:8px; }
.kpi-percentile { font-size:14px; color:#006b21; font-weight:800; }
.kpi-sample { font-size:12px; color:#697587; margin-top:8px; }
.kpi-note { font-size:11px; color:#7a8492; margin-top:4px; line-height:1.25; }
.insight { padding:16px; background:linear-gradient(135deg,#f4fff5,#ffffff); }
.insight h4 { color:#126224; margin:0 0 8px; font-size:15px; font-weight:900; }
.insight p { margin:0; font-size:14px; line-height:1.42; }
.grid-main { display:grid; grid-template-columns: 1.6fr .9fr .9fr; gap:12px; margin-bottom:12px; }
.grid-bottom { display:grid; grid-template-columns: 1.1fr 1fr 1fr; gap:12px; }
.panel-title { font-size:16px; font-weight:900; padding:14px 16px 0; text-transform:uppercase; }
.panel-sub { font-weight:400; text-transform:none; color:#4f5b6b; }
.panel-body { padding:8px 14px 14px; }
.simulation { background:linear-gradient(135deg,#f7fbff,#fff); border-color:#bcd7f7; }
.sim-note { border:1px solid #bed6ff; background:#f3f8ff; color:#123f86; padding:12px; border-radius:7px; font-size:13px; margin-top:12px; }
.takeaway { border:1px solid #cbdff6; background:#f9fcff; padding:12px; border-radius:7px; margin-top:12px; font-size:13px; }
.situation-detail-panel { border-top:1px solid #e4e9f1; margin-top:8px; padding-top:12px; }
.situation-detail-title { display:flex; justify-content:space-between; gap:12px; font-size:13px; font-weight:900; color:#0c1728; text-transform:uppercase; }
.situation-definition { color:#5f6b7a; font-size:12px; line-height:1.35; margin:6px 0 10px; }
.detail-grid { display:grid; grid-template-columns: repeat(4, minmax(90px,1fr)); gap:8px; }
.detail-pill { border:1px solid #e0e6ef; border-radius:7px; padding:8px; background:#fbfcff; }
.detail-label { color:#667386; font-size:11px; font-weight:800; text-transform:uppercase; }
.detail-value { color:#07101f; font-size:17px; font-weight:900; margin-top:2px; }
.detail-sub { color:#697587; font-size:11px; margin-top:2px; }
.detail-warning { border:1px solid #ffd9a8; background:#fff8ed; color:#855400; padding:8px; border-radius:7px; font-size:12px; margin-bottom:8px; }
.heatmap-note { color:#687485; font-size:11px; margin-top:6px; }
.simple-table { width:100%; border-collapse:collapse; margin-top:12px; font-size:12px; }
.simple-table th { background:#f4f6f9; font-weight:800; padding:8px; border-bottom:1px solid #d9e0ea; text-align:right; }
.simple-table th:first-child,.simple-table td:first-child { text-align:left; }
.simple-table td { padding:8px; border-bottom:1px solid #e5eaf1; text-align:right; }
.footer-note { margin:14px 2px 0; color:#5c6674; font-size:12px; }
@media (max-width: 1100px) { .dashboard-shell { grid-template-columns:1fr; } .grid-main,.grid-bottom,.kpi-grid,.detail-grid{ grid-template-columns:1fr; } .sidebar{position:relative;} }
"

initial_seasons <- available_app_seasons("NCAA")
initial_team_choices <- get_team_choices("NCAA")
initial_nfl_team_choices <- get_team_choices("NFL")

ui <- shiny::fluidPage(
  theme = bslib::bs_theme(version = 5),
  shiny::tags$head(
    shiny::tags$style(app_css),
    shiny::tags$script(shiny::HTML("
      $(document).on('shiny:disconnected', function() {
        document.body.classList.add('app-disconnected');
      });
      $(document).on('shiny:connected', function() {
        document.body.classList.remove('app-disconnected');
      });
    "))
  ),
  shiny::div(
    class = "dashboard-shell",
    shiny::div(class = "loading-banner", shiny::div(class = "loading-spinner"), shiny::span("Loading play-by-play data and rebuilding charts...")),
    shiny::div(
      class = "sidebar",
      shiny::div(
        class = "brand",
        shiny::div(class = "brand-ball"),
        shiny::div(shiny::div(class = "brand-title", shiny::HTML("GRIDIRON <span>DNA</span> LAB")), shiny::div(class = "brand-sub", "OFFENSIVE IDENTITY EXPLORER"))
      ),
      shiny::div(
        class = "side-panel",
        shiny::h3("CONTROLS"),
        shiny::selectInput("league", "League", choices = c("NCAA FBS" = "NCAA", "NFL" = "NFL"), selected = "NCAA"),
        shiny::conditionalPanel(
          condition = "input.league == 'NCAA'",
          shiny::selectInput("ncaa_team", "Team", choices = initial_team_choices, selected = default_team_for_league("NCAA", initial_team_choices), selectize = FALSE)
        ),
        shiny::conditionalPanel(
          condition = "input.league == 'NFL'",
          shiny::selectInput("nfl_team", "Team", choices = initial_nfl_team_choices, selected = default_team_for_league("NFL", initial_nfl_team_choices), selectize = FALSE)
        ),
        shiny::selectInput("season", "Season", choices = initial_seasons, selected = initial_seasons[[1]]),
        shiny::selectInput("metric", "Metric (Heatmap)", choices = HEATMAP_METRICS, selected = "epa"),
        shiny::selectInput("situation_filter", "Situation Filter", choices = SITUATION_CHOICES, selected = "All Situations"),
        shiny::actionButton("refresh_data", "Refresh Dashboard", class = "refresh-btn"),
        shiny::div(class = "refresh-note", shiny::textOutput("refresh_status"))
      ),
      shiny::div(
        class = "side-panel",
        shiny::h3("MINIMUM SAMPLE FILTER"),
        shiny::div(class = "about-copy", "Only show cells with at least ", shiny::strong(shiny::textOutput("min_sample_text", inline = TRUE)), " plays"),
        shiny::sliderInput("min_plays", NULL, min = 10, max = 100, value = 30, step = 5)
      ),
      shiny::div(
        class = "side-panel",
        shiny::h3("ABOUT"),
        shiny::div(class = "about-copy", "Explore where teams generate value, how they compare to peers, and how changing behavior projects against an efficiency frontier.")
      )
    ),
    shiny::div(
      class = "main",
      shiny::uiOutput("team_header"),
      shiny::div(class = "card kpi-grid", shiny::uiOutput("kpi_cards"), shiny::uiOutput("dna_insight")),
      shiny::div(
        class = "grid-main",
        shiny::div(
          class = "card",
          shiny::div(class = "panel-title", "Offensive EPA Per Play By Field Position & Situation"),
          shiny::div(
            class = "panel-body",
            shiny::plotOutput("field_heatmap", height = "330px"),
            shiny::div(class = "heatmap-note", "Gray cells are below the minimum sample filter or have no qualifying plays."),
            shiny::uiOutput("situation_details")
          )
        ),
        shiny::div(class = "card", shiny::div(class = "panel-title", "Team Identity ", shiny::span(class = "panel-sub", "(Percentile vs Peers)")), shiny::div(class = "panel-body", shiny::plotOutput("identity_bars", height = "330px"))),
        shiny::div(
          class = "card simulation",
          shiny::div(class = "panel-title", "What-If Simulation"),
          shiny::div(
            class = "panel-body",
            shiny::p("Adjust team behavior and see projected impact on EPA per play. The projection updates as the slider moves."),
            shiny::selectInput("behavior", "Behavior to Adjust", choices = c("Pass Rate"), selected = "Pass Rate"),
            shiny::uiOutput("simulation_control_status"),
            shiny::sliderInput("new_pass_rate", "New Pass Rate", min = 25, max = 85, value = 65, step = 1, post = "%"),
            shiny::uiOutput("simulation_panel")
          )
        )
      ),
      shiny::div(
        class = "grid-bottom",
        shiny::div(class = "card", shiny::div(class = "panel-title", "Top 10 Highest Value Situations"), shiny::div(class = "panel-body", DT::dataTableOutput("top_situations_table"))),
        shiny::div(class = "card", shiny::div(class = "panel-title", "Efficiency Frontier: Pass Rate vs EPA Per Play"), shiny::div(class = "panel-body", shiny::plotOutput("frontier_plot", height = "310px"))),
        shiny::div(class = "card", shiny::div(class = "panel-title", "EPA Per Play By Play Type"), shiny::div(class = "panel-body", shiny::plotOutput("play_type_plot", height = "310px")))
      ),
      shiny::div(class = "footer-note", "Metrics: EPA per play and situational efficiency. Percentiles compare to same-league peers meeting the minimum sample filter; negative play and turnover/sack risk percentiles are inverted so higher is better.")
    )
  )
)

### Server ----------------------------------------------------------------

server <- function(input, output, session) {
  data_cache <- shiny::reactiveValues()

  shiny::observeEvent(input$league, {
    seasons <- available_app_seasons(input$league)
    shiny::updateSelectInput(session, "season", choices = seasons, selected = seasons[[1]])
  }, ignoreInit = FALSE)

  output$min_sample_text <- shiny::renderText(input$min_plays)

  selected_team_id <- shiny::reactive({
    shiny::req(input$league)
    choices <- get_team_choices(input$league)
    values <- unname(choices)
    raw_team <- if (input$league == "NFL") input$nfl_team else input$ncaa_team
    if (!is.null(raw_team) && !is.na(raw_team) && raw_team %in% values) {
      return(raw_team)
    }
    default_team_for_league(input$league, choices)
  })

  data_context <- shiny::reactive({
    shiny::req(input$league, input$season)
    input$refresh_data
    league <- input$league
    season <- as.integer(input$season)
    key <- paste(league, season, sep = "_")
    dat <- data_cache[[key]]
    if (is.null(dat)) {
      dat <- shiny::withProgress(
        message = "Loading play-by-play data",
        detail = glue::glue("{league} {season}: downloading and normalizing plays. This can take up to a minute on first load."),
        value = 0.2,
        {
          loaded <- load_play_data(league, seasons = season)
          shiny::incProgress(0.8, detail = "Building dashboard metrics and charts.")
          loaded
        }
      )
      data_cache[[key]] <- dat
    }
    list(league = league, season = season, data = dat, loaded_at = Sys.time())
  })

  output$refresh_status <- shiny::renderText({
    if (is.null(input$refresh_data) || input$refresh_data == 0) {
      return("Graphs load for the selected league/season; first load can take up to a minute. Click Refresh Dashboard to redraw from cached data.")
    }
    ctx <- data_context()
    if (!identical(ctx$league, input$league) || !identical(ctx$season, as.integer(input$season))) {
      return("League or season changed. Click Refresh Dashboard to reload graph data.")
    }
    glue::glue("Loaded {ctx$league} {ctx$season}. Team, metric, situation, and sample filters update the dashboard.")
  })

  all_play_data <- shiny::reactive({
    ctx <- data_context()
    shiny::validate(shiny::need(identical(ctx$league, input$league) && identical(ctx$season, as.integer(input$season)), "League or season changed. Click Refresh Dashboard to reload graph data."))
    ctx$data
  })

  selected_identity <- shiny::reactive({
    shiny::req(input$league)
    get_team_identity(input$league, selected_team_id())
  })

  selected_play_data <- shiny::reactive({
    shiny::req(all_play_data(), selected_team_id())
    team_id <- selected_team_id()
    dat <- all_play_data() %>% dplyr::filter(.data$team == .env$team_id)
    shiny::validate(shiny::need(nrow(dat) > 0, "No qualifying offensive plays were found for this team and season. Some current FBS members do not have cfbfastR play data before joining FBS."))
    dat
  })

  filtered_team_data <- shiny::reactive({
    filter_situations(selected_play_data(), input$situation_filter)
  })

  peer_metrics <- shiny::reactive({
    compute_team_metrics(filter_situations(all_play_data(), input$situation_filter)) %>%
      qualify_peer_metrics(input$min_plays) %>%
      add_metric_percentiles()
  })

  team_metrics <- shiny::reactive({
    team_id <- selected_team_id()
    peer_metrics() %>% dplyr::filter(.data$team == .env$team_id)
  })

  top_tbl <- shiny::reactive({
    top_situations(filtered_team_data(), min_plays = input$min_plays, n = TOP_SITUATIONS_N, situations = input$situation_filter)
  })

  situation_detail <- shiny::reactive({
    situation_summary(
      team_dat = selected_play_data(),
      peer_dat = all_play_data(),
      selected_team = selected_team_id(),
      situations = input$situation_filter,
      min_plays = input$min_plays
    )
  })

  simulation <- shiny::reactive({
    new_rate <- if (is.null(input$new_pass_rate) || is.na(input$new_pass_rate)) 0.65 else input$new_pass_rate / 100
    simulate_pass_rate_projection(
      team_dat = selected_play_data(),
      peer_dat = all_play_data(),
      selected_team = selected_team_id(),
      new_pass_rate = new_rate,
      situations = input$situation_filter,
      min_plays = input$min_plays
    )
  })

  output$team_header <- shiny::renderUI({
    id <- selected_identity()
    shiny::div(
      class = "topbar",
      shiny::div(class = "team-title", team_logo_tag(id, 58), shiny::div(shiny::div(class = "team-name", id$display_name[[1]]), shiny::div(class = "team-meta", glue::glue("{input$season} Season ({id$conference[[1]]} {id$subdivision[[1]]})")))),
      shiny::div(class = "source-card", shiny::div("Data Source: nflfastR / cfbfastR"), shiny::div(glue::glue("Last Updated: {format(Sys.Date(), '%B %d, %Y')}")))
    )
  })

  output$kpi_cards <- shiny::renderUI({
    m <- team_metrics()
    shiny::validate(shiny::need(nrow(m) == 1, "Metrics unavailable."))
    shiny::tagList(
      kpi_card("EPA per Play", fmt_num(m$epa, 2), m$epa_percentile, m$plays, "kpi-blue"),
      kpi_card("Success Rate", fmt_pct(m$success), m$success_percentile, m$plays, "kpi-green"),
      kpi_card("Explosive Play %", fmt_pct(m$explosive), m$explosive_percentile, m$plays, "kpi-mint"),
      kpi_card("Negative Play %", fmt_pct(m$negative), m$negative_percentile, m$plays, "kpi-red", percentile_label = "avoidance pct", note = "lower rate is better"),
      kpi_card("Pass Rate", fmt_pct(m$pass_rate), m$pass_rate_percentile, m$pass_rush_plays, "kpi-blue", percentile_label = "tendency pct", note = "descriptive, not quality")
    )
  })

  output$dna_insight <- shiny::renderUI({
    shiny::div(class = "insight", shiny::h4("TEAM DNA INSIGHT"), shiny::p(dna_insight_text(selected_identity(), team_metrics(), top_tbl(), simulation())))
  })

  output$situation_details <- shiny::renderUI({
    detail <- situation_detail()
    warning <- if (!isTRUE(detail$is_valid[[1]])) {
      shiny::div(class = "detail-warning", detail$message[[1]])
    }
    shiny::div(
      class = "situation-detail-panel",
      shiny::div(
        class = "situation-detail-title",
        shiny::span("Situation Details"),
        shiny::span(detail$situation[[1]])
      ),
      shiny::div(class = "situation-definition", detail$definition[[1]]),
      warning,
      shiny::div(
        class = "detail-grid",
        shiny::div(class = "detail-pill", shiny::div(class = "detail-label", "Plays"), shiny::div(class = "detail-value", scales::comma(detail$plays[[1]])), shiny::div(class = "detail-sub", glue::glue("{detail$peer_count[[1]]} peer teams"))),
        shiny::div(class = "detail-pill", shiny::div(class = "detail-label", "EPA / Play"), shiny::div(class = "detail-value", fmt_num(detail$epa[[1]], 2)), shiny::div(class = "detail-sub", glue::glue("{ordinal(detail$epa_percentile[[1]])} pct, {fmt_rank(detail$epa_rank[[1]], detail$peer_count[[1]])}"))),
        shiny::div(class = "detail-pill", shiny::div(class = "detail-label", "Success"), shiny::div(class = "detail-value", fmt_pct(detail$success[[1]])), shiny::div(class = "detail-sub", glue::glue("{ordinal(detail$success_percentile[[1]])} percentile"))),
        shiny::div(class = "detail-pill", shiny::div(class = "detail-label", "Explosive"), shiny::div(class = "detail-value", fmt_pct(detail$explosive[[1]])), shiny::div(class = "detail-sub", glue::glue("{ordinal(detail$explosive_percentile[[1]])} percentile"))),
        shiny::div(class = "detail-pill", shiny::div(class = "detail-label", "Negative"), shiny::div(class = "detail-value", fmt_pct(detail$negative[[1]])), shiny::div(class = "detail-sub", glue::glue("{ordinal(detail$negative_percentile[[1]])} avoidance pct"))),
        shiny::div(class = "detail-pill", shiny::div(class = "detail-label", "Pass Rate"), shiny::div(class = "detail-value", fmt_pct(detail$pass_rate[[1]])), shiny::div(class = "detail-sub", glue::glue("{ordinal(detail$pass_rate_percentile[[1]])} tendency pct")))
      )
    )
  })

  output$field_heatmap <- shiny::renderPlot({
    df <- summarise_heatmap(selected_play_data(), input$situation_filter, min_plays = input$min_plays)
    shiny::validate(shiny::need(nrow(df) > 0, "No heatmap data for this filter."))
    plot_field_heatmap(df, input$metric)
  }, res = 96)

  output$identity_bars <- shiny::renderPlot({
    m <- team_metrics()
    shiny::validate(shiny::need(nrow(m) == 1, "Metrics unavailable."))
    plot_identity_bars(m)
  }, res = 96)

  output$simulation_control_status <- shiny::renderUI({
    sim <- simulation()
    if (isTRUE(sim$is_valid)) {
      shiny::div(
        shiny::div(glue::glue("Current Pass Rate: {fmt_pct(sim$current_pass_rate)}")),
        shiny::div(class = "refresh-note", glue::glue("Current slider target: {fmt_pct(sim$new_pass_rate, 1)}. Move the slider to refresh the projection immediately."))
      )
    } else {
      shiny::div(
        shiny::div("Current Pass Rate: NA"),
        shiny::div(class = "sim-note", sim$message)
      )
    }
  })

  output$simulation_panel <- shiny::renderUI({
    sim <- simulation()
    if (!isTRUE(sim$is_valid)) {
      return(shiny::div(class = "sim-note", sim$message))
    }

    shiny::tagList(
      simple_metric_table(data.frame(
        Metric = c("EPA per Play", "Success Rate", "Explosive Play %"),
        Current = c(fmt_num(sim$current, 2), fmt_pct(sim$current_success), fmt_pct(sim$current_explosive)),
        Projected = c(fmt_num(sim$projected, 2), fmt_pct(sim$projected_success), fmt_pct(sim$projected_explosive)),
        Change = c(sprintf("%+.2f", sim$delta), sprintf("%+.1f%%", 100 * (sim$projected_success - sim$current_success)), sprintf("%+.1f%%", 100 * (sim$projected_explosive - sim$current_explosive))),
        check.names = FALSE
      )),
      shiny::div(class = "sim-note", glue::glue("Changing pass rate to {fmt_pct(sim$new_pass_rate, 1)} projects EPA/play change of {sprintf('%+.2f', sim$delta)}. Estimates use team splits plus a league peer efficiency frontier with volume penalties.")),
      shiny::div(class = "takeaway", glue::glue("Key takeaway: efficient pass rate range is near {fmt_pct(sim$optimal_rate, 1)} for this peer environment."))
    )
  })

  output$frontier_plot <- shiny::renderPlot({
    pm <- peer_metrics()
    sim <- simulation()
    shiny::validate(shiny::need(nrow(pm) > 2 && isTRUE(sim$is_valid), "Frontier unavailable."))
    id <- selected_identity()
    plot_frontier_chart(pm, sim, selected_team_id(), id)
  }, res = 96)

  output$play_type_plot <- shiny::renderPlot({
    df <- detailed_play_type_summary(filtered_team_data())
    id <- selected_identity()
    plot_play_type_chart(df, id)
  }, res = 96)

  output$top_situations_table <- DT::renderDataTable({
    raw_tbl <- top_tbl()
    if (nrow(raw_tbl) == 0) {
      return(DT::datatable(
        data.frame(Message = glue::glue("No situation buckets meet the current minimum sample of {input$min_plays} plays.")),
        options = list(dom = "t", pageLength = 1, ordering = FALSE),
        rownames = FALSE
      ))
    }
    tbl <- raw_tbl %>%
      dplyr::mutate(
        `EPA / Play` = round(.data$`EPA / Play`, 2),
        `Success Rate` = scales::percent(.data$`Success Rate`, accuracy = 0.1),
        `Explosive Play %` = scales::percent(.data$`Explosive Play %`, accuracy = 0.1)
      ) %>%
      dplyr::rename(Situation = situation_bucket)
    DT::datatable(tbl, options = list(dom = "t", pageLength = 10, ordering = FALSE), rownames = TRUE)
  })
}

### Run --------------------------------------------------------------------

shinyApp(ui = ui, server = server)

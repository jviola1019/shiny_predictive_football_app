source("app.R", local = TRUE)

verify_real_team <- function(label, dat, team) {
  team_dat <- dat[dat$team == team, , drop = FALSE]
  stopifnot(nrow(team_dat) > 0)

  for (situation in c("Third Down", "Two-Minute Drill", "Other")) {
    filtered <- filter_situations(team_dat, situation)
    heat <- summarise_heatmap(team_dat, situation, min_plays = 1)
    detail <- situation_summary(team_dat, dat, team, situation, min_plays = 1)
    top <- top_situations(filtered, min_plays = 1, situations = situation)

    stopifnot(nrow(filtered) > 0)
    stopifnot(nrow(heat) == 20)
    stopifnot(sum(heat$n_plays) == nrow(filtered))
    stopifnot(detail$plays[[1]] == nrow(filtered))
    stopifnot(nrow(top) > 0)
  }

  metrics <- compute_team_metrics(dat) |>
    qualify_peer_metrics(DEFAULT_MIN_PLAYS) |>
    add_metric_percentiles()
  row <- metrics[metrics$team == team, , drop = FALSE]
  stopifnot(nrow(row) == 1)

  stopifnot(all.equal(row$epa, mean(team_dat$epa, na.rm = TRUE), tolerance = 1e-12))
  stopifnot(all.equal(row$success, mean(team_dat$success, na.rm = TRUE), tolerance = 1e-12))
  stopifnot(all.equal(row$explosive, mean(team_dat$explosive, na.rm = TRUE), tolerance = 1e-12))
  stopifnot(all.equal(row$negative, mean(team_dat$negative, na.rm = TRUE), tolerance = 1e-12))
  stopifnot(all.equal(row$turnover_sack_risk, mean(team_dat$turnover_sack_risk, na.rm = TRUE), tolerance = 1e-12))
  stopifnot(all.equal(row$pass_rate, sum(team_dat$is_pass, na.rm = TRUE) / sum(team_dat$is_pass | team_dat$is_rush, na.rm = TRUE), tolerance = 1e-12))

  for (metric in names(METRIC_DIRECTIONS)) {
    values <- metrics[[metric]]
    rank_values <- if (METRIC_DIRECTIONS[[metric]] == "lower") -values else values
    manual_pct <- 100 * (rank(rank_values, ties.method = "average", na.last = "keep")[metrics$team == team] - 1) / (sum(!is.na(values)) - 1)
    stopifnot(all.equal(row[[paste0(metric, "_percentile")]], manual_pct, tolerance = 1e-12))
  }

  sim_same <- simulate_pass_rate_projection(team_dat, dat, team, row$pass_rate[[1]], min_plays = DEFAULT_MIN_PLAYS)
  sim_high <- simulate_pass_rate_projection(team_dat, dat, team, 0.85, min_plays = DEFAULT_MIN_PLAYS)
  sim_low <- simulate_pass_rate_projection(team_dat, dat, team, 0.25, min_plays = DEFAULT_MIN_PLAYS)
  stopifnot(isTRUE(sim_same$is_valid))
  stopifnot(isTRUE(sim_high$is_valid))
  stopifnot(isTRUE(sim_low$is_valid))
  stopifnot(all.equal(sim_same$delta, 0, tolerance = 1e-10))
  stopifnot(is.finite(sim_high$projected))
  stopifnot(is.finite(sim_low$projected))
  stopifnot(!isTRUE(all.equal(sim_high$projected, sim_low$projected, tolerance = 1e-12)))

  cat(label, "verified:", team, "plays:", nrow(team_dat),
      "third:", sum(team_dat$third_down),
      "two_minute:", sum(team_dat$two_minute),
      "other:", sum(team_dat$other_situation), "\n")
}

nfl_season <- get_latest_nfl_season()
nfl <- load_play_data("NFL", seasons = nfl_season, prefer_cache = FALSE)
verify_real_team("NFL smoke OK", nfl, "ARI")

cfb_season <- get_latest_cfb_season()
cfb <- load_play_data("NCAA", seasons = cfb_season, prefer_cache = FALSE)
verify_real_team("NCAA smoke OK", cfb, "Tennessee")

cat("Real-data smoke complete:", "NFL", nfl_season, "NCAA", cfb_season, "\n")

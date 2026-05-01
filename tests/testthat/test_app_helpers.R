app_path <- if (file.exists("app.R")) "app.R" else file.path("..", "..", "app.R")
source(app_path, local = TRUE)

make_model_sample <- function() {
  teams <- paste0("T", 1:8)
  pass_rates <- c(0.30, 0.40, 0.50, 0.58, 0.62, 0.70, 0.80, 0.85)
  team_epa <- c(-0.10, 0.02, 0.12, 0.18, 0.19, 0.14, 0.02, -0.05)

  rows <- lapply(seq_along(teams), function(i) {
    n <- 40
    pass_n <- round(n * pass_rates[[i]])
    is_pass <- c(rep(TRUE, pass_n), rep(FALSE, n - pass_n))
    is_rush <- !is_pass
    epa <- rep(team_epa[[i]], n) + rep(c(0.15, -0.05), length.out = n)
    yardline <- rep(seq(5, 95, by = 10), length.out = n)
    yards_gained <- rep(c(4, 8, 22, -2), length.out = n)
    down <- rep(1:4, length.out = n)
    turnover_vec <- rep(c(FALSE, FALSE, FALSE, TRUE), length.out = n)
    sack_vec <- rep(c(FALSE, TRUE, FALSE, FALSE), length.out = n)
    half_seconds <- rep(c(90, 400, 800, 1300), length.out = n)
    red_zone <- yardline <= 20
    early_downs <- down <= 2
    third_down <- down == 3
    two_minute <- half_seconds <= 120

    data.frame(
      league = "TEST",
      season = 2025,
      team = teams[[i]],
      epa = epa,
      yardline_100 = yardline,
      yards_gained = yards_gained,
      down = down,
      distance = rep(c(10, 4, 8, 2), length.out = n),
      half_seconds_remaining = half_seconds,
      play_type_general = ifelse(is_pass, "Pass", "Rush"),
      detailed_play_type = rep(c("Pass", "Rush", "Screen", "Play Action Pass", "RPO"), length.out = n),
      turnover = turnover_vec,
      sack = sack_vec,
      is_pass = is_pass,
      is_rush = is_rush,
      success = as.integer(epa > 0),
      explosive = as.integer(epa >= 0.25),
      negative = as.integer(yards_gained < 0 | turnover_vec | sack_vec),
      turnover_sack_risk = as.integer(rep(c(FALSE, TRUE, FALSE, TRUE), length.out = n)),
      red_zone = red_zone,
      early_downs = early_downs,
      third_down = third_down,
      two_minute = two_minute,
      other_situation = !(red_zone | early_downs | third_down | two_minute),
      field_zone = field_zone(yardline),
      down_distance_bucket = down_distance_bucket(down, rep(c(10, 4, 8, 2), length.out = n)),
      situation_bucket = ifelse(red_zone, "Red Zone (Inside 20)", paste(down_distance_bucket(down, rep(c(10, 4, 8, 2), length.out = n)), "|", field_zone(yardline))),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, rows)
}

testthat::test_that("team registry has exact NFL and NCAA FBS identity coverage", {
  registry <- read_team_registry()

  required_cols <- c(
    "league", "data_team_id", "display_name", "short_name", "abbreviation",
    "conference", "subdivision", "primary_color", "secondary_color", "logo_url"
  )
  testthat::expect_true(all(required_cols %in% names(registry)))
  testthat::expect_false(any(duplicated(paste(registry$league, registry$data_team_id))))

  nfl <- registry[registry$league == "NFL", ]
  ncaa <- registry[registry$league == "NCAA", ]

  testthat::expect_equal(nrow(nfl), 32)
  testthat::expect_equal(length(unique(nfl$data_team_id)), 32)
  testthat::expect_true(all(c("ARI", "ATL", "BAL", "BUF", "CAR", "CHI", "CIN", "CLE",
                              "DAL", "DEN", "DET", "GB", "HOU", "IND", "JAX", "KC",
                              "LA", "LAC", "LV", "MIA", "MIN", "NE", "NO", "NYG",
                              "NYJ", "PHI", "PIT", "SEA", "SF", "TB", "TEN", "WAS") %in% nfl$data_team_id))

  testthat::expect_equal(nrow(ncaa), 138)
  testthat::expect_equal(length(unique(ncaa$data_team_id)), 138)
  testthat::expect_true(all(c("North Dakota State", "Sacramento State", "Delaware", "Missouri State") %in% ncaa$data_team_id))
  testthat::expect_equal(ncaa$display_name[ncaa$data_team_id == "Tennessee"], "Tennessee Volunteers")
  testthat::expect_equal(nfl$display_name[nfl$data_team_id == "ARI"], "Arizona Cardinals")
  testthat::expect_equal(ncaa$display_name[ncaa$data_team_id == "Alabama"], "Alabama Crimson Tide")
  testthat::expect_equal(ncaa$display_name[ncaa$data_team_id == "BYU"], "BYU Cougars")
  testthat::expect_equal(ncaa$display_name[ncaa$data_team_id == "California"], "California Golden Bears")
  testthat::expect_equal(ncaa$display_name[ncaa$data_team_id == "Michigan"], "Michigan Wolverines")
  testthat::expect_equal(ncaa$display_name[ncaa$data_team_id == "Texas"], "Texas Longhorns")
  testthat::expect_equal(ncaa$display_name[ncaa$data_team_id == "Miami"], "Miami Hurricanes")

  uniform_cols <- c("league", "data_team_id", "display_name", "short_name", "abbreviation", "conference", "subdivision", "primary_color", "secondary_color")
  testthat::expect_false(any(is.na(registry[uniform_cols]) | registry[uniform_cols] == ""))
  testthat::expect_false(any(duplicated(paste(registry$league, registry$display_name))))
  testthat::expect_false(any(duplicated(paste(registry$league, registry$display_name, registry$abbreviation))))
  testthat::expect_equal(nrow(get_team_table("NCAA", registry)), 138)
  testthat::expect_equal(nrow(get_team_table("NFL", registry)), 32)
  testthat::expect_equal(length(get_team_choices("NCAA")), 138)
  testthat::expect_equal(length(get_team_choices("NFL")), 32)
  testthat::expect_equal(default_team_for_league("NCAA"), "Tennessee")
  testthat::expect_equal(default_team_for_league("NFL"), "ARI")
  testthat::expect_equal(get_team_identity("NCAA", "Tennessee", registry)$display_name, "Tennessee Volunteers")
  testthat::expect_equal(get_team_identity("NFL", "ARI", registry)$display_name, "Arizona Cardinals")
})

testthat::test_that("team selector choices are league-specific and non-duplicated", {
  ncaa_choices <- get_team_choices("NCAA")
  nfl_choices <- get_team_choices("NFL")

  testthat::expect_equal(length(ncaa_choices), 138)
  testthat::expect_equal(length(nfl_choices), 32)
  testthat::expect_false(any(duplicated(names(ncaa_choices))))
  testthat::expect_false(any(duplicated(names(nfl_choices))))
  testthat::expect_true("Tennessee Volunteers (TENN)" %in% names(ncaa_choices))
  testthat::expect_true("Arizona Cardinals (ARI)" %in% names(nfl_choices))
  testthat::expect_false(any(unname(ncaa_choices) %in% unname(nfl_choices)))
})

testthat::test_that("team header identity changes with league and team inputs", {
  shiny::testServer(server, {
    session$setInputs(league = "NCAA", ncaa_team = "Tennessee", season = 2025)
    session$flushReact()
    html <- paste(as.character(output$team_header), collapse = "")
    testthat::expect_match(html, "Tennessee Volunteers")
    testthat::expect_match(html, "teamlogos/ncaa")
    testthat::expect_match(output$refresh_status, "Graphs load")

    session$setInputs(ncaa_team = "Alabama")
    session$flushReact()
    html <- paste(as.character(output$team_header), collapse = "")
    testthat::expect_match(html, "Alabama Crimson Tide")

    session$setInputs(league = "NFL", ncaa_team = "Tennessee", season = 2025)
    session$flushReact()
    testthat::expect_equal(selected_team_id(), "ARI")
    html <- paste(as.character(output$team_header), collapse = "")
    testthat::expect_match(html, "Arizona Cardinals")

    session$setInputs(league = "NFL", nfl_team = "ARI", season = 2025)
    session$flushReact()
    html <- paste(as.character(output$team_header), collapse = "")
    testthat::expect_match(html, "Arizona Cardinals")
    testthat::expect_match(html, "teamlogos/nfl")
  })
})

testthat::test_that("NCAA season clamping stops at latest supported public data season", {
  clamped <- clamp_season_range("NCAA", c(2024, 2026), today = as.Date("2026-04-30"))
  testthat::expect_equal(clamped, c(2024L, 2025L))
  testthat::expect_equal(season_sequence("NCAA", c(2024, 2026), today = as.Date("2026-04-30")), 2024:2025)
  testthat::expect_equal(get_latest_cfb_season(today = as.Date("2026-09-01")), 2025L)
})

testthat::test_that("NFL schema adapter maps and derives normalized fields", {
  pbp <- data.frame(
    season = c(2025, 2025, 2025, 2025),
    posteam = c("KC", "KC", "LV", "KC"),
    epa = c(0.5, -0.2, 2.1, -0.4),
    yardline_100 = c(19, 50, 80, 35),
    yards_gained = c(5, 21, -2, 4),
    down = c(1, 3, 4, 2),
    ydstogo = c(10, 7, 3, 8),
    half_seconds_remaining = c(100, 500, 60, 700),
    pass = c(1, 1, 0, 1),
    rush = c(0, 0, 1, 0),
    play_type = c("pass", "pass", "run", "pass"),
    desc = c("screen pass complete", "play action pass sacked", "inside zone rush", "short pass complete"),
    turnover = c(0, 1, 0, 0),
    sack = c(0, 1, 0, 0)
  )

  out <- normalize_nfl_pbp(pbp)

  testthat::expect_equal(out$team, c("KC", "KC", "LV", "KC"))
  testthat::expect_equal(out$epa, c(0.5, -0.2, 2.1, -0.4))
  testthat::expect_equal(out$yardline_100, c(19, 50, 80, 35))
  testthat::expect_equal(out$half_seconds_remaining, c(100, 500, 60, 700))
  testthat::expect_equal(out$play_type_general, c("Pass", "Pass", "Rush", "Pass"))
  testthat::expect_equal(out$detailed_play_type, c("Screen", "Play Action Pass", "Rush", "Pass"))
  testthat::expect_equal(out$success, c(1L, 0L, 1L, 0L))
  testthat::expect_equal(out$explosive, c(0L, 1L, 1L, 0L))
  testthat::expect_equal(out$negative, c(0L, 1L, 1L, 0L))
  testthat::expect_equal(out$turnover_sack_risk, c(0L, 1L, 0L, 0L))
  testthat::expect_equal(out$field_zone, c("Red Zone 20-10", "Own 40-50", "Own 10-40", "Opp 50-30"))
  testthat::expect_equal(out$down_distance_bucket, c("1st & 10", "3rd & 6-10", "4th Down", "2nd & 6-10"))
  testthat::expect_true(out$red_zone[[1]])
  testthat::expect_true(out$third_down[[2]])
  testthat::expect_true(out$two_minute[[1]])
})

testthat::test_that("NCAA schema adapter maps current cfbfastR column names", {
  pbp <- data.frame(
    season = c(2025, 2025, 2025, 2025),
    pos_team = c("Alabama", "Alabama", "Tennessee", "Alabama"),
    EPA = c(0.7, -0.3, 2.2, -0.6),
    yards_to_goal = c(15, 65, 30, 45),
    yards_gained = c(4, 22, -1, 6),
    down = c(2, 3, 1, 2),
    distance = c(4, 8, 10, 7),
    TimeSecsRem = c(119, 900, 2000, 650),
    play_type = c("Pass Reception", "Rush", "RPO", "Pass Reception"),
    play_text = c("screen pass", "rush fumble", "run pass option", "short pass complete"),
    offense_play = c(1, 1, 1, 1),
    pass = c(1, 0, 1, 1),
    rush = c(0, 1, 0, 0),
    turnover = c(0, 1, 0, 0),
    sack_vec = c(0, 0, 0, 0)
  )

  out <- normalize_ncaa_pbp(pbp)

  testthat::expect_equal(out$team, c("Alabama", "Alabama", "Tennessee", "Alabama"))
  testthat::expect_equal(out$epa, c(0.7, -0.3, 2.2, -0.6))
  testthat::expect_equal(out$yardline_100, c(15, 65, 30, 45))
  testthat::expect_equal(out$half_seconds_remaining, c(119, 900, 2000, 650))
  testthat::expect_equal(out$play_type_general, c("Pass", "Rush", "Pass", "Pass"))
  testthat::expect_equal(out$detailed_play_type, c("Screen", "Rush", "RPO", "Pass"))
  testthat::expect_equal(out$success, c(1L, 0L, 1L, 0L))
  testthat::expect_equal(out$explosive, c(0L, 1L, 1L, 0L))
  testthat::expect_equal(out$negative, c(0L, 1L, 1L, 0L))
  testthat::expect_equal(out$turnover_sack_risk, c(0L, 1L, 0L, 0L))
  testthat::expect_true(out$red_zone[[1]])
  testthat::expect_true(out$third_down[[2]])
})

testthat::test_that("situation filters allow overlapping labels", {
  pbp <- data.frame(
    season = 2025,
    posteam = "KC",
    epa = 1,
    yardline_100 = 10,
    yards_gained = 5,
    down = 1,
    ydstogo = 10,
    half_seconds_remaining = 100,
    pass = 1,
    rush = 0
  )
  out <- normalize_nfl_pbp(pbp)
  expanded <- expand_situations(out, SITUATION_CHOICES)

  testthat::expect_true(all(c("Red Zone", "Early Downs", "Two-Minute Drill") %in% expanded$situation))
  testthat::expect_equal(nrow(filter_situations(out, c("Red Zone", "Early Downs"))), 1)
})

testthat::test_that("third down, two-minute, and other details are explicit", {
  pbp <- data.frame(
    season = rep(2025, 4),
    posteam = rep("KC", 4),
    epa = c(0.2, -0.1, 0.4, 0.1),
    yardline_100 = c(50, 50, 50, 10),
    yards_gained = c(7, 0, 2, 4),
    down = c(3, 4, 4, 1),
    ydstogo = c(7, 2, 1, 10),
    half_seconds_remaining = c(500, 60, 500, 60),
    pass = c(1, 1, 0, 1),
    rush = c(0, 0, 1, 0)
  )
  out <- normalize_nfl_pbp(pbp)

  testthat::expect_equal(sum(out$third_down), 1)
  testthat::expect_equal(sum(out$two_minute), 2)
  testthat::expect_equal(sum(out$other_situation), 1)
  testthat::expect_equal(nrow(filter_situations(out, "Third Down")), 1)
  testthat::expect_equal(nrow(filter_situations(out, "Two-Minute Drill")), 2)
  testthat::expect_equal(nrow(filter_situations(out, "Other")), 1)

  third_bucket <- add_situation_detail_bucket(filter_situations(out, "Third Down"), "Third Down")
  two_bucket <- add_situation_detail_bucket(filter_situations(out, "Two-Minute Drill"), "Two-Minute Drill")
  other_bucket <- add_situation_detail_bucket(filter_situations(out, "Other"), "Other")

  testthat::expect_equal(third_bucket$situation_bucket, "3rd & 6-10 | Own 40-50")
  testthat::expect_true(all(grepl("^Two-Minute \\|", two_bucket$situation_bucket)))
  testthat::expect_equal(other_bucket$situation_bucket, "Other | 4th Down | Own 40-50")

  heat <- summarise_heatmap(out, "Third Down", min_plays = 30)
  testthat::expect_equal(nrow(heat), 20)
  testthat::expect_equal(unique(as.character(heat$situation)), "Third Down")
  testthat::expect_equal(sum(heat$n_plays), 1)
  testthat::expect_true(any(heat$n_plays == 0))
  testthat::expect_true(all(heat$insufficient))

  detail <- situation_summary(out, out, "KC", "Other", min_plays = 1)
  testthat::expect_equal(detail$situation, "Other")
  testthat::expect_match(detail$definition, "outside red zone")
  testthat::expect_equal(detail$plays, 1)
  testthat::expect_true(detail$is_valid)
})

testthat::test_that("percentiles and ranks handle ties, lower-is-better metrics, and small samples", {
  metrics <- data.frame(
    team = c("A", "B", "C"),
    plays = c(10, 10, 10),
    epa = c(1, 1, 3),
    success = c(0.4, 0.6, 0.8),
    explosive = c(0.1, 0.2, 0.3),
    negative = c(0.1, 0.3, 0.3),
    pass_rate = c(0.2, 0.6, 0.8),
    turnover_sack_risk = c(0.05, 0.10, 0.10)
  )

  pct <- add_metric_percentiles(metrics)

  testthat::expect_equal(pct$epa_percentile, c(25, 25, 100))
  testthat::expect_equal(pct$epa_rank, c(2.5, 2.5, 1))
  testthat::expect_equal(pct$negative_percentile, c(100, 25, 25))
  testthat::expect_equal(pct$negative_rank, c(1, 2.5, 2.5))
  testthat::expect_equal(pct$turnover_sack_risk_percentile, c(100, 25, 25))
  testthat::expect_equal(add_metric_percentiles(metrics[1, ])$epa_percentile, NA_real_)
  testthat::expect_equal(qualify_peer_metrics(metrics, min_plays = 11)$team, character())
})

testthat::test_that("negative play percentile is an avoidance percentile", {
  metrics <- data.frame(
    team = c("Best", "Mid", "Worst"),
    plays = c(60, 60, 60),
    epa = c(0, 0, 0),
    success = c(0.5, 0.5, 0.5),
    explosive = c(0.1, 0.1, 0.1),
    negative = c(0.20, 0.35, 0.50),
    pass_rate = c(0.5, 0.5, 0.5),
    turnover_sack_risk = c(0.01, 0.05, 0.10)
  )

  pct <- add_metric_percentiles(metrics)

  testthat::expect_equal(pct$negative_rank, c(1, 2, 3))
  testthat::expect_equal(pct$negative_percentile, c(100, 50, 0))
  testthat::expect_equal(pct$turnover_sack_risk_percentile, c(100, 50, 0))
})

testthat::test_that("top situations enforce minimum sample and sort by EPA per play", {
  dat <- data.frame(
    team = "A",
    epa = c(rep(0.40, 4), rep(0.20, 4), rep(0.90, 2)),
    success = c(rep(1, 4), rep(0.5, 4), rep(1, 2)),
    explosive = c(rep(0.25, 4), rep(0.10, 4), rep(0.50, 2)),
    situation_bucket = c(rep("1st & 10 | Own 40-50", 4), rep("3rd & 6-10 | Opp 50-30", 4), rep("Small Sample", 2))
  )

  out <- top_situations(dat, min_plays = 3, n = 5)

  testthat::expect_equal(out$situation_bucket, c("1st & 10 | Own 40-50", "3rd & 6-10 | Opp 50-30"))
  testthat::expect_equal(out$Plays, c(4L, 4L))
})

testthat::test_that("core statistics and graph builders work on fixed model data", {
  dat <- make_model_sample()
  metrics <- compute_team_metrics(dat) %>% add_metric_percentiles()
  selected <- metrics[metrics$team == "T4", ]

  hand <- dat[dat$team == "T4", ]
  testthat::expect_equal(selected$plays, nrow(hand))
  testthat::expect_equal(selected$epa, mean(hand$epa), tolerance = 1e-12)
  testthat::expect_equal(selected$success, mean(hand$success), tolerance = 1e-12)
  testthat::expect_equal(selected$explosive, mean(hand$explosive), tolerance = 1e-12)
  testthat::expect_equal(selected$negative, mean(hand$negative), tolerance = 1e-12)
  testthat::expect_equal(selected$pass_rate, sum(hand$is_pass) / sum(hand$is_pass | hand$is_rush), tolerance = 1e-12)
  testthat::expect_equal(selected$turnover_sack_risk, mean(hand$turnover_sack_risk), tolerance = 1e-12)

  heat <- summarise_heatmap(hand, situations = "All Situations", min_plays = 1)
  play_type <- detailed_play_type_summary(hand)
  identity <- data.frame(primary_color = "#FF8200", abbreviation = "T4", stringsAsFactors = FALSE)
  frontier <- fit_pass_rate_frontier(metrics)
  sim <- list(frontier = frontier)

  testthat::expect_true(all(c("yard_bin_start", "yard_bin_mid", "yard_bin_width") %in% names(heat)))
  testthat::expect_true(all(heat$yard_bin_mid >= 0 & heat$yard_bin_mid <= 100))
  testthat::expect_true(all(heat$yard_bin_width == 5))
  for (situation in c("Third Down", "Two-Minute Drill", "Other")) {
    situation_heat <- summarise_heatmap(hand, situations = situation, min_plays = 1)
    testthat::expect_equal(unique(as.character(situation_heat$situation)), situation)
    testthat::expect_equal(nrow(situation_heat), 20)
    testthat::expect_error(ggplot2::ggplot_build(plot_field_heatmap(situation_heat, "epa")), NA)
  }

  plots <- list(
    plot_field_heatmap(heat, "epa"),
    plot_field_heatmap(heat, "success"),
    plot_identity_bars(selected),
    plot_frontier_chart(metrics, sim, "T4", identity),
    plot_play_type_chart(play_type, identity)
  )

  for (plot in plots) {
    testthat::expect_s3_class(plot, "ggplot")
    testthat::expect_error(ggplot2::ggplot_build(plot), NA)
  }
})

testthat::test_that("pass-rate simulation is guarded and penalizes extreme changes", {
  identity <- data.frame(
    play_type_general = c("Pass", "Rush"),
    epa = c(0.4, -0.1),
    n = c(60, 40)
  )

  sim <- simulate_epa_change(identity, 0.5)
  testthat::expect_true(sim$is_valid)
  testthat::expect_equal(sim$baseline_epa, 0.2, tolerance = 1e-12)
  testthat::expect_equal(sim$new_epa, 0.1415, tolerance = 1e-12)
  testthat::expect_equal(sim$delta, -0.0585, tolerance = 1e-12)

  invalid <- simulate_epa_change(identity[identity$play_type_general == "Pass", ], 0.5)
  testthat::expect_false(invalid$is_valid)
  testthat::expect_true(is.na(invalid$new_epa))

  peer_metrics <- data.frame(
    team = paste0("T", 1:8),
    plays = rep(100, 8),
    pass_rate = c(0.30, 0.40, 0.50, 0.58, 0.62, 0.70, 0.80, 0.85),
    epa = c(-0.10, 0.02, 0.12, 0.18, 0.19, 0.14, 0.02, -0.05)
  )
  frontier <- fit_pass_rate_frontier(peer_metrics)
  testthat::expect_gt(predict_frontier_epa(frontier, 0.65), predict_frontier_epa(frontier, 0.85))
})

testthat::test_that("what-if pass-rate projection updates deterministically and is not monotone by volume", {
  dat <- make_model_sample()
  team_dat <- dat[dat$team == "T4", ]

  near <- simulate_pass_rate_projection(team_dat, dat, "T4", 0.62, min_plays = 10)
  extreme <- simulate_pass_rate_projection(team_dat, dat, "T4", 0.85, min_plays = 10)

  testthat::expect_true(near$is_valid)
  testthat::expect_true(extreme$is_valid)
  testthat::expect_equal(near$current, mean(team_dat$epa), tolerance = 1e-12)
  testthat::expect_equal(near$current_pass_rate, sum(team_dat$is_pass) / sum(team_dat$is_pass | team_dat$is_rush), tolerance = 1e-12)
  testthat::expect_equal(near$new_pass_rate, 0.62, tolerance = 1e-12)
  testthat::expect_lt(extreme$projected, near$projected)

  low_sample <- simulate_pass_rate_projection(team_dat, dat, "T4", 0.65, min_plays = 100)
  testthat::expect_false(low_sample$is_valid)
  testthat::expect_match(low_sample$message, "at least 100")
})

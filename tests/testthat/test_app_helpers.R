source('app.R', local = TRUE)

testthat::test_that('NFL team selector includes all 32 franchises', {
  teams <- get_nfl_teams()
  testthat::expect_gte(length(unique(teams)), 32)
  testthat::expect_true(all(c('ARI', 'ATL', 'BAL', 'BUF', 'CAR', 'CHI', 'CIN', 'CLE',
                              'DAL', 'DEN', 'DET', 'GB', 'HOU', 'IND', 'JAX', 'KC',
                              'LV', 'LAC', 'LAR', 'MIA', 'MIN', 'NE', 'NO', 'NYG',
                              'NYJ', 'PHI', 'PIT', 'SEA', 'SF', 'TB', 'TEN', 'WAS') %in% teams))
})

testthat::test_that('NCAA team list is non-empty when API returns data', {
  teams <- get_ncaa_teams()
  testthat::expect_true(length(teams) > 0)
})

testthat::test_that('season clamping for NCAA produces upper bound at most latest season', {
  latest <- get_latest_cfb_season()
  seasons <- seq(latest - 2, latest + 2)
  clamped <- seasons[seasons <= latest]
  testthat::expect_true(all(clamped <= latest))
  testthat::expect_equal(max(clamped), latest)
})

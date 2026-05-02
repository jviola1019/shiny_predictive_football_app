# shiny_predictive_football_app

Gridiron DNA Lab is a Shiny app for NFL and NCAA FBS offensive identity analysis. It uses football play-by-play data, so it avoids the prohibited assignment examples: Old Faithful, BAS 475 time-series content, and the Case 9 movie/video-game recommender data.

## Team Coverage

- NFL: 32 active teams.
- NCAA: 138 current FBS teams in the tracked registry.

The NCAA selector uses `data/team_registry.csv` so app launch and CI do not require a CollegeFootballData API key. NCAA play-by-play seasons are clamped to the latest public `cfbfastR` season; on April 30, 2026, that means 2025.

## Assignment Rubric Check

- Widgets: league dropdown, team dropdown, season dropdown, heatmap metric dropdown, situation filter dropdown, and minimum-play slider.
- Plots: field-position heatmap, peer identity percentile chart, pass-rate efficiency frontier, and play-type EPA chart.
- Table/R output: sortable Top 10 Highest Value Situations table with selected-situation buckets.
- Text label: dynamic team header, KPI labels, minimum sample text, Team DNA Insight, loading/progress text, and Situation Details definitions.
- Functionality: league/team selectors are league-specific, the top team name/logo changes immediately, `Refresh Dashboard` loads graph data for the selected league/season, and metric/situation/sample/pass-rate controls update the dashboard after data is loaded.

## Verification

```r
Rscript -e "parse(file='app.R'); cat('parse ok\n')"
Rscript -e "source('app.R', local=TRUE); cat('app sourced\n')"
Rscript -e "testthat::test_dir('tests/testthat')"
Rscript scripts/smoke_real_data.R
```

`scripts/smoke_real_data.R` downloads real NFL and NCAA data and verifies Arizona and Tennessee have nonzero offensive plays, nonzero Third Down/Two-Minute/Other situation rows, completed heatmap rows, situation details, top buckets, manual metric/percentile agreement, and finite What-If projections with a zero-change baseline at the current pass rate.

## Local Reconnect Notes

If the browser shows a Shiny disconnect message during local development, first refresh `http://127.0.0.1:3838`. A disconnect usually means the browser websocket was tied to an old R session after a restart, or the R process was busy downloading play-by-play data. The deployed app should use bundled cached play data in `data/play_data/`; rebuild those cache files after model changes or before publishing:

```r
Rscript scripts/build_play_data_cache.R
```

If it stays disconnected locally, stop old `Rscript` app processes and start one clean app process:

```r
shiny::runApp(".", host = "127.0.0.1", port = 3838, launch.browser = TRUE)
```

## Publishing

Preferred submission for the +5 bonus is shinyapps.io. Run these from this project folder after the verification commands pass.

```r
install.packages(c(
  "shiny", "nflfastR", "nflreadr", "cfbfastR", "ggplot2", "dplyr",
  "tidyr", "scales", "DT", "glue", "bslib", "purrr", "rsconnect"
))
```

1. Create or log in to a shinyapps.io account.
2. In shinyapps.io, open Account -> Tokens, click Show, and copy the `rsconnect::setAccountInfo(...)` command.
3. Paste that command in the R console. Do not paste the token into `app.R` or commit it to GitHub.
4. Deploy the whole app directory:

```r
rsconnect::deployApp(
  appDir = ".",
  appFiles = c(
    "app.R",
    "R/model_settings.R",
    "data/team_registry.csv",
    "data/play_data/pbp_NFL_2025.rds",
    "data/play_data/pbp_NCAA_2025.rds"
  ),
  appName = "gridiron-dna-lab",
  appTitle = "Gridiron DNA Lab"
)
```

`app.R`, `R/model_settings.R`, `data/team_registry.csv`, and the `data/play_data/*.rds` cache files must all be in the deployed directory. After deployment, open the shinyapps.io URL, switch league/team/situation, confirm plots load, then submit that URL in the Canvas comment for the bonus-point method.

Fallback submission:

1. In RStudio, clear the Environment pane.
2. Source everything in `app.R` above `shinyApp(ui = ui, server = server)`.
3. Confirm `ui`, `server`, and helper objects exist.
4. Save the workspace as `myapp.RData`.
5. Reopen RStudio, load `myapp.RData`, and run `shinyApp(ui = ui, server = server)` to confirm it works before uploading.

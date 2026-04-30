## -----------------------------------------------------------------------------
## Gridiron DNA Lab: Offensive Identity Explorer
##
## This Shiny application explores NFL and NCAA offensive tendencies using
## play‑by‑play data from the nflfastR and cfbfastR packages.  It presents
## interactive heatmaps, summary tables and a simple counterfactual
## simulation so users can explore how altering pass/run balance might
## affect expected efficiency.  The app retrieves real data at runtime and
## performs no data fabrication or simulation of play events.  It is
## intentionally designed to scale with new seasons; the season slider
## defaults to the current year so that future seasons (e.g. 2026) can be
## selected once data become available.

### Package management -----------------------------------------------------

# Define the packages required by the application.  If any are not
# installed on the host system they will be installed from CRAN on first
# run.  Internet access is required during installation.  Some data
# retrieval functions (particularly for NCAA) may require API keys – see
# the cfbfastR documentation for details.
required_pkgs <- c(
  "shiny", "nflfastR", "nflreadr", "cfbfastR", "ggplot2", "dplyr",
  "tidyr", "scales", "DT", "glue", "bslib", "purrr"
)

missing <- setdiff(required_pkgs, rownames(installed.packages()))
if (length(missing) > 0) {
  message("Installing missing packages: ", paste(missing, collapse = ", "))
  install.packages(missing, repos = "https://cloud.r-project.org")
}

lapply(required_pkgs, function(pkg) {
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
})

### Helper functions -------------------------------------------------------

get_latest_cfb_season <- function() {
  if ("most_recent_cfb_season" %in% getNamespaceExports("cfbfastR")) {
    return(cfbfastR::most_recent_cfb_season())
  }
  as.integer(format(Sys.Date(), "%Y")) - 1L
}

get_nfl_teams <- function() {
  nflreadr::teams_colors_logos %>%
    dplyr::arrange(team_name) %>%
    dplyr::pull(team_abbr) %>%
    unique()
}

get_ncaa_teams <- function() {
  info <- tryCatch({
    if ("cfbd_teams" %in% getNamespaceExports("cfbfastR")) {
      cfbfastR::cfbd_teams()
    } else {
      cfbfastR::cfbd_team_info(only_fbs = FALSE)
    }
  }, error = function(e) {
    data.frame(school = character())
  })
  team_col <- dplyr::case_when(
    "school" %in% names(info) ~ "school",
    "team" %in% names(info) ~ "team",
    TRUE ~ NA_character_
  )
  if (is.na(team_col)) {
    return(character())
  }
  info %>%
    dplyr::filter(!is.na(.data[[team_col]]), .data[[team_col]] != "") %>%
    dplyr::distinct(.data[[team_col]]) %>%
    dplyr::arrange(.data[[team_col]]) %>%
    dplyr::pull(.data[[team_col]]) %>%
    unique()
}

#' Load play‑by‑play data for the specified league, team(s) and seasons.
#'
#' For NFL, nflfastR::load_pbp() downloads play‑by‑play data from the
#' nflfastR GitHub repository.  For NCAA, cfbd_play_by_play() from
#' cfbfastR is used.  Plays are filtered to the selected offensive
#' team(s) and cleaned to remove missing EPA or yardline fields.  A
#' derived situation label categorises plays into Red Zone, Early
#' Downs, Third Down, Two‑Minute Drill, or Other.  Additional derived
#' indicators for success, explosiveness, negativity and a
#' coarse play type (Pass/Rush/Other) facilitate later summarisation.
#'
#' @param league  Character: "NFL" or "NCAA".
#' @param team    Character vector of team abbreviations (offense).
#' @param seasons Integer vector of seasons (years).
#' @return A data frame of plays with derived columns.
load_play_data <- function(league, team, seasons) {
  if (league == "NFL") {
    max_season <- nflreadr::most_recent_season()
    seasons <- seasons[seasons <= max_season]
    validate(
      need(length(seasons) > 0, glue::glue("No NFL seasons available. Latest available season is {max_season}."))
    )
    message(glue::glue("Downloading NFL play‑by‑play data for {paste(seasons, collapse=', ')}..."))
    pbp <- nflfastR::load_pbp(seasons)
    dat <- pbp %>%
      dplyr::filter(posteam %in% team, !is.na(epa), !is.na(yardline_100)) %>%
      dplyr::mutate(
        league = "NFL",
        play_type_general = dplyr::case_when(
          pass == 1 ~ "Pass",
          rush == 1 ~ "Rush",
          TRUE ~ "Other"
        ),
        success = dplyr::if_else(epa > 0, 1, 0),
        explosive = dplyr::if_else(abs(epa) > 2 | yards_gained >= 20, 1, 0),
        negative = dplyr::if_else(epa < 0, 1, 0),
        situation = dplyr::case_when(
          yardline_100 <= 20 ~ "Red Zone",
          down <= 2 ~ "Early Downs",
          down == 3 ~ "Third Down",
          half_seconds_remaining <= 120 ~ "Two‑Minute Drill",
          TRUE ~ "Other"
        )
      )
  } else {
    max_season <- as.integer(format(Sys.Date(), "%Y"))
    seasons <- seasons[seasons <= max_season]
    validate(
      need(length(seasons) > 0, glue::glue("No NCAA seasons available. Latest supported year is {max_season}."))
    )
    message(glue::glue("Downloading NCAA play‑by‑play data for {paste(seasons, collapse=', ')}..."))
    pbp <- cfbfastR::load_cfb_pbp(seasons = seasons, db = FALSE)
    dat <- pbp %>%
      dplyr::filter(offense_play == 1, offense %in% team, !is.na(epa), !is.na(yardline_100)) %>%
      dplyr::mutate(
        league = "NCAA",
        play_type_general = dplyr::case_when(
          play_type %in% c("PASS", "SACK", "SCRAMBLE") ~ "Pass",
          play_type %in% c("RUSH", "QB RUSH") ~ "Rush",
          TRUE ~ "Other"
        ),
        success = dplyr::if_else(epa > 0, 1, 0),
        explosive = dplyr::if_else(abs(epa) > 2 | yards_gained >= 20, 1, 0),
        negative = dplyr::if_else(epa < 0, 1, 0),
        situation = dplyr::case_when(
          yardline_100 <= 20 ~ "Red Zone",
          down <= 2 ~ "Early Downs",
          down == 3 ~ "Third Down",
          half_seconds_remaining <= 120 ~ "Two‑Minute Drill",
          TRUE ~ "Other"
        )
      )
  }
  return(dat)
}

#' Summarise plays into bins by yardline and situation, computing
#' aggregated metrics.  Bins with fewer plays than the specified
#' threshold are marked as insufficient for analysis.  A yardline bin
#' width of five yards provides enough resolution without overcrowding
#' the heatmap.
#'
#' @param dat       Data frame from load_play_data().
#' @param yard_bin_size Integer: width of yardline bins (e.g., 5 yards).
#' @param min_plays Minimum plays required for inclusion in heatmap.
#' @return A data frame with metrics per bin and situation.
summarise_heatmap <- function(dat, yard_bin_size = 5, min_plays = 30) {
  bins <- seq(0, 100, by = yard_bin_size)
  dat %>%
    dplyr::mutate(
      yard_bin = cut(
        yardline_100,
        breaks = bins,
        include.lowest = TRUE,
        labels = paste(head(bins, -1), tail(bins, -1), sep = "‑")
      )
    ) %>%
    dplyr::group_by(yard_bin, situation) %>%
    dplyr::summarise(
      n_plays   = dplyr::n(),
      epa       = mean(epa, na.rm = TRUE),
      success   = mean(success, na.rm = TRUE),
      explosive = mean(explosive, na.rm = TRUE),
      negative  = mean(negative, na.rm = TRUE),
      pass_rate = mean(play_type_general == "Pass", na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(insufficient = n_plays < min_plays)
}

#' Summarise team identity for selected situations.  Returns aggregated
#' metrics for pass and rush plays across all selected situations.
#'
#' @param dat             Play data frame.
#' @param situations      Character vector of situations to include.
#' @return Data frame with pass and rush metrics and play counts.
summarise_identity <- function(dat, situations) {
  df <- dat
  if (!"All" %in% situations) {
    df <- df %>% dplyr::filter(situation %in% situations)
  }
  df %>%
    dplyr::filter(play_type_general %in% c("Pass", "Rush")) %>%
    dplyr::group_by(play_type_general) %>%
    dplyr::summarise(
      epa       = mean(epa, na.rm = TRUE),
      success   = mean(success, na.rm = TRUE),
      explosive = mean(explosive, na.rm = TRUE),
      negative  = mean(negative, na.rm = TRUE),
      n         = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::mutate(pass_rate = n / sum(n))
}

#' Simulate expected EPA given a new pass rate.  Uses linear interpolation
#' between pass and rush EPA based on the proposed pass rate.  This simple
#' model assumes that efficiency of individual play types remains
#' constant as volume changes, which is a reasonable first‑order
#' approximation for exploratory analysis.
#'
#' @param identity_df Data frame from summarise_identity().
#' @param new_pass_rate Numeric between 0 and 1 representing desired pass rate.
#' @return A list with baseline_epa, new_epa and delta (difference).
simulate_epa_change <- function(identity_df, new_pass_rate) {
  pass_epa <- identity_df %>% dplyr::filter(play_type_general == "Pass") %>% dplyr::pull(epa)
  rush_epa <- identity_df %>% dplyr::filter(play_type_general == "Rush") %>% dplyr::pull(epa)
  current_pass_rate <- identity_df %>% dplyr::filter(play_type_general == "Pass") %>% dplyr::pull(pass_rate)
  baseline <- (current_pass_rate * pass_epa) + ((1 - current_pass_rate) * rush_epa)
  new_val  <- (new_pass_rate * pass_epa) + ((1 - new_pass_rate) * rush_epa)
  list(
    baseline_epa = baseline,
    new_epa      = new_val,
    delta        = new_val - baseline
  )
}

### User interface --------------------------------------------------------

ui <- shiny::fluidPage(
  theme = bslib::bs_theme(
    bootswatch = "darkly",
    primary   = "#00A65A",    # green accent for positive values
    secondary = "#444444",
    base_font = bslib::font_google("Roboto"),
    code_font = bslib::font_google("Fira Code"),
    heading_font = bslib::font_google("Montserrat")
  ),
  shiny::titlePanel("Gridiron DNA Lab: Offensive Identity Explorer"),
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      width = 3,
      shiny::selectInput(
        inputId = "league",
        label   = "League",
        choices = c("NFL", "NCAA"),
        selected = "NFL"
      ),
      shiny::uiOutput("team_selector"),
      shiny::sliderInput(
        inputId = "seasons",
        label   = "Seasons",
        min     = 1999,
        max     = as.integer(format(Sys.Date(), "%Y")),
        value   = c(as.integer(format(Sys.Date(), "%Y")) - 3,
                   as.integer(format(Sys.Date(), "%Y"))),
        step    = 1,
        sep     = ""
      ),
      shiny::selectInput(
        inputId = "metric",
        label   = "Metric",
        choices = c(
          "EPA per Play"   = "epa",
          "Success Rate"   = "success",
          "Explosive Rate" = "explosive",
          "Negative Rate"  = "negative",
          "Pass Rate"      = "pass_rate"
        ),
        selected = "epa"
      ),
      shiny::checkboxGroupInput(
        inputId = "situations",
        label   = "Situations (select one or more)",
        choices = c("Red Zone", "Early Downs", "Third Down", "Two‑Minute Drill", "Other"),
        selected = c("Red Zone", "Early Downs", "Third Down")
      ),
      shiny::sliderInput(
        inputId = "pass_rate_adjust",
        label   = "Simulated Pass Rate (%)",
        min     = 0,
        max     = 100,
        value   = 50,
        step    = 1
      ),
      shiny::actionButton(
        inputId = "update",
        label   = "Update",
        class   = "btn-success"
      )
    ),
    shiny::mainPanel(
      width = 9,
      shiny::fluidRow(
        shiny::column(12, shiny::h4(shiny::textOutput("summary_text"), style="margin-top:10px;")),
        shiny::column(12, shiny::plotOutput("heatmap", height = "400px")),
        shiny::column(6,  shiny::plotOutput("profile_plot",   height = "350px")),
        shiny::column(6,  shiny::plotOutput("simulation_plot", height = "350px")),
        shiny::column(12, DT::dataTableOutput("situations_table"))
      )
    )
  )
)

### Server logic ---------------------------------------------------------

server <- function(input, output, session) {
  # Reactive value storing loaded play data keyed by a hash of inputs
  data_cache <- reactiveValues()

  # Generate team list UI dynamically based on league
  output$team_selector <- shiny::renderUI({
    if (input$league == "NFL") {
      # team abbreviations dataset is provided by nflreadr in recent releases
      teams <- nflreadr::teams_colors_logos %>%
        dplyr::arrange(team_name) %>%
        dplyr::pull(team_abbr)
    } else {
      teams <- get_ncaa_teams()
    }
    shiny::selectizeInput(
      inputId = "team",
      label   = "Team (offense)",
      choices = teams,
      selected = ifelse(length(teams) > 0, teams[[1]], NA),
      options = list(placeholder = "Select a team...",
                     maxOptions = 1000)
    )
  })

  # Reactive expression to generate a unique key for caching data
  cache_key <- reactive({
    paste(input$league, paste(sort(input$team), collapse = ":"), paste(input$seasons, collapse = "-"), sep = "_")
  })

  # Reactive expression: load play data when the update button is clicked
  play_data <- eventReactive(input$update, {
    key <- cache_key()
    if (!is.null(data_cache[[key]])) {
      return(data_cache[[key]])
    }
    isolate({
      dat <- load_play_data(input$league, input$team, seq(input$seasons[1], input$seasons[2]))
      data_cache[[key]] <<- dat
      return(dat)
    })
  })

  # Heatmap summarisation reactive
  heatmap_data <- reactive({
    req(play_data())
    summarise_heatmap(play_data())
  })

  # Identity summary reactive for selected situations
  identity_data <- reactive({
    req(play_data())
    summarise_identity(play_data(), input$situations)
  })

  # Summary text output
  output$summary_text <- shiny::renderText({
    req(play_data())
    total_plays <- nrow(play_data())
    avg_epa <- mean(play_data()$epa, na.rm = TRUE)
    glue::glue("Loaded {total_plays} offensive plays for {paste(input$team, collapse=', ')} ",
               "\nAverage EPA per play: {round(avg_epa, 3)}")
  })

  # Heatmap plot output
  output$heatmap <- shiny::renderPlot({
    df <- heatmap_data()
    metric_col <- input$metric
    # compute value and mark insufficient bins
    df <- df %>%
      dplyr::mutate(
        value = .data[[metric_col]],
        display_value = dplyr::if_else(insufficient, NA_real_, value)
      )
    gg <- ggplot2::ggplot(df, ggplot2::aes(x = yard_bin, y = situation, fill = display_value)) +
      ggplot2::geom_tile(color = NA) +
      ggplot2::scale_x_discrete(drop = FALSE, guide = ggplot2::guide_axis(angle = 90)) +
      ggplot2::scale_y_discrete(drop = FALSE) +
      ggplot2::labs(
        x = "Yardline (distance from opponent end zone)",
        y = "Situation",
        fill = names(c(
          "epa"       = "EPA per Play",
          "success"   = "Success Rate",
          "explosive" = "Explosive Rate",
          "negative"  = "Negative Rate",
          "pass_rate" = "Pass Rate"
        )[metric_col])
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1),
        panel.grid = ggplot2::element_blank(),
        plot.background = ggplot2::element_rect(fill = NA, colour = NA)
      )
    # Diverging colour scale: red for negative, green for positive
    if (metric_col == "negative") {
      # invert for negative rate (high negative should be red)
      gg <- gg + ggplot2::scale_fill_gradient2(
        low = scales::muted("green"), mid = "white", high = scales::muted("red"),
        midpoint = median(df$value, na.rm = TRUE), na.value = "#444444"
      )
    } else {
      gg <- gg + ggplot2::scale_fill_gradient2(
        low = scales::muted("red"), mid = "white", high = scales::muted("green"),
        midpoint = median(df$value, na.rm = TRUE), na.value = "#444444"
      )
    }
    gg
  }, res = 96)

  # Profile plot: pass vs rush metrics as horizontal bars
  output$profile_plot <- shiny::renderPlot({
    df <- identity_data()
    metrics_long <- df %>%
      dplyr::select(play_type_general, epa, success, explosive, negative) %>%
      tidyr::pivot_longer(-play_type_general, names_to = "metric", values_to = "value") %>%
      dplyr::mutate(metric = dplyr::recode(metric,
        epa       = "EPA per Play",
        success   = "Success Rate",
        explosive = "Explosive Rate",
        negative  = "Negative Rate"
      ))
    ggplot2::ggplot(metrics_long, ggplot2::aes(x = value, y = metric, fill = play_type_general)) +
      ggplot2::geom_col(position = ggplot2::position_dodge()) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "gray60") +
      ggplot2::scale_fill_manual(values = c("Pass" = scales::muted("blue"), "Rush" = scales::muted("orange"))) +
      ggplot2::labs(
        x = "Value", y = "Metric", fill = "Play Type",
        title = "Team Identity Profile"
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        legend.position = "bottom",
        plot.title = ggplot2::element_text(size = 13, face = "bold")
      )
  }, res = 96)

  # Simulation plot: baseline vs simulated EPA
  output$simulation_plot <- shiny::renderPlot({
    df <- identity_data()
    sim <- simulate_epa_change(df, input$pass_rate_adjust / 100)
    sim_df <- data.frame(
      Scenario = c("Current", glue::glue("Pass Rate = {input$pass_rate_adjust}%")),
      EPA = c(sim$baseline_epa, sim$new_epa)
    )
    ggplot2::ggplot(sim_df, ggplot2::aes(x = Scenario, y = EPA, fill = Scenario)) +
      ggplot2::geom_col(width = 0.6) +
      ggplot2::scale_fill_manual(values = c(scales::muted("purple"), scales::muted("green"))) +
      ggplot2::labs(
        x = NULL, y = "Expected EPA per Play",
        title = "Pass Rate Simulation"
      ) +
      ggplot2::geom_text(ggplot2::aes(label = round(EPA, 3)), vjust = -0.5, color = "white", size = 4) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        legend.position = "none",
        plot.title = ggplot2::element_text(size = 13, face = "bold")
      )
  }, res = 96)

  # Situations table summarising metrics across situations
  output$situations_table <- DT::renderDataTable({
    req(play_data())
    metric_col <- input$metric
    tbl <- play_data() %>%
      dplyr::group_by(situation) %>%
      dplyr::summarise(
        plays = dplyr::n(),
        epa = mean(epa, na.rm = TRUE),
        success = mean(success, na.rm = TRUE),
        explosive = mean(explosive, na.rm = TRUE),
        negative = mean(negative, na.rm = TRUE),
        pass_rate = mean(play_type_general == "Pass", na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::arrange(dplyr::desc(.data[[metric_col]]))
    tbl <- tbl %>%
      dplyr::rename(
        "EPA per Play"   = epa,
        "Success Rate"   = success,
        "Explosive Rate" = explosive,
        "Negative Rate"  = negative,
        "Pass Rate"      = pass_rate
      )
    DT::datatable(
      tbl,
      options = list(pageLength = 10, scrollX = TRUE),
      rownames = FALSE
    )
  })
}

### Run the application ----------------------------------------------------

shinyApp(ui = ui, server = server)

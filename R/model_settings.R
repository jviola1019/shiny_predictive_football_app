CFBFASTR_LATEST_PUBLIC_SEASON <- 2025L

DEFAULT_MIN_PLAYS <- 30L
HEATMAP_YARD_BIN_SIZE <- 5L
TOP_SITUATIONS_N <- 10L

SITUATION_CHOICES <- c("All Situations", "Early Downs", "Third Down", "Red Zone", "Two-Minute Drill", "Other")
SITUATION_FLAG_MAP <- c(
  "Early Downs" = "early_downs",
  "Third Down" = "third_down",
  "Red Zone" = "red_zone",
  "Two-Minute Drill" = "two_minute",
  "Other" = "other_situation"
)
SITUATION_ROW_LEVELS <- c("Early Downs", "Third Down", "Red Zone", "Two-Minute Drill", "Other")

SITUATION_DEFINITIONS <- c(
  "All Situations" = "All qualifying offensive plays for the selected team, season, and league.",
  "Early Downs" = "First and second down plays. This can overlap with red zone and two-minute situations.",
  "Third Down" = "Third down plays, grouped by yards to go and field zone for detailed buckets.",
  "Red Zone" = "Offensive plays snapped from the opponent 20-yard line or closer.",
  "Two-Minute Drill" = "Offensive plays in the last 2:00 of either half, using normalized half-seconds remaining.",
  "Other" = "Plays outside red zone, early downs, third down, and two-minute drill; this is intentionally sparse."
)

HEATMAP_METRICS <- c(
  "EPA per Play" = "epa",
  "Success Rate" = "success",
  "Explosive Play %" = "explosive",
  "Negative Play %" = "negative",
  "Pass Rate" = "pass_rate",
  "Turnover / Sack Risk" = "turnover_sack_risk"
)

METRIC_LABELS <- c(
  epa = "EPA per Play",
  success = "Success Rate",
  explosive = "Explosive Play %",
  negative = "Negative Play %",
  pass_rate = "Pass Rate",
  turnover_sack_risk = "Turnover / Sack Risk"
)

METRIC_DIRECTIONS <- c(
  epa = "higher",
  success = "higher",
  explosive = "higher",
  negative = "lower",
  pass_rate = "descriptive",
  turnover_sack_risk = "lower"
)

METRIC_DEFINITIONS <- c(
  epa = "Average expected points added per offensive play.",
  success = "Share of plays with EPA greater than 0.",
  explosive = "Share of plays with EPA at least 2.0 or yards gained at least 20.",
  negative = "Share of plays with lost yardage, a sack, or a turnover. Lower is better.",
  pass_rate = "Pass attempts divided by pass plus rush plays. Descriptive tendency, not quality.",
  turnover_sack_risk = "Share of plays ending in a sack or turnover. Lower is better."
)

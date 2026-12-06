# ============================================================
# 00_setup_pop.R
# Purpose: Shared setup for the popularity study — vivid
#          palette, helpers, paths, options.
# ============================================================

options(scipen = 999)
set.seed(603)

# ---- Vivid, colour-blind-safe palette ----------------------
# Bright but accessible; high contrast on white backgrounds.
vivid <- c(
  coral    = "#FF5E5B",   # positive / high
  teal     = "#00B4A6",   # response
  gold     = "#FFC145",   # neutral
  indigo   = "#3D348B",   # dark accent
  sky      = "#4DA8DA",   # secondary
  violet   = "#B185DB",   # secondary
  lime     = "#7AC74F",   # categorical
  pink     = "#EF476F",   # negative / low
  grey     = "#6C757D"    # neutral grey
)

# Predictor -> colour map (one vivid colour per predictor)
predictor_cols <- c(
  popularity       = "#00B4A6",
  valence          = "#FF5E5B",
  danceability     = "#FFC145",
  energy           = "#EF476F",
  loudness         = "#3D348B",
  acousticness     = "#4DA8DA",
  instrumentalness = "#B185DB",
  speechiness      = "#7AC74F",
  tempo            = "#FF5E5B",
  duration_min     = "#6C757D"
)

# Reusable vivid theme
theme_vivid <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", colour = vivid["indigo"],
                                      size = base_size + 3),
      plot.subtitle    = element_text(colour = vivid["grey"], size = base_size - 1),
      axis.title       = element_text(colour = vivid["indigo"], face = "bold"),
      axis.text        = element_text(colour = "#333333"),
      strip.text       = element_text(face = "bold", colour = "white"),
      strip.background = element_rect(fill = vivid["indigo"], colour = NA),
      panel.grid.major = element_line(colour = "#EEEEEE"),
      panel.grid.minor = element_blank(),
      legend.position  = "none"
    )
}

# ---- Paths -------------------------------------------------
path_data    <- "data"
path_figures <- file.path("output", "figures")
path_tables  <- file.path("output", "tables")
dir.create(path_figures, recursive = TRUE, showWarnings = FALSE)
dir.create(path_tables,  recursive = TRUE, showWarnings = FALSE)

cat("Popularity setup complete.\n")
# ============================================================
# 00_setup.R
# Purpose: Project setup, load requested package stack,
#          global options, folder creation.
# Stack: ggplot2 (tidyverse), MASS, GGally, olsrr,
#        lmtest, car, leaps, broom
# ============================================================

# --- Install once if needed --------------------------------
# install.packages(c("tidyverse", "MASS", "GGally", "olsrr",
#                    "lmtest", "car", "leaps", "broom"))

# --- Load libraries ----------------------------------------
library(tidyverse)   # ggplot2, dplyr, readr, tibble, etc.
library(MASS)        # boxcox, studres, stdres
library(GGally)      # ggpairs, ggcorr
library(olsrr)       # ols_step_both_*, ols_vif_tol, ols_plot_*
library(lmtest)      # bptest, dwtest, resettest, lrtest
library(car)         # vif, Anova, avPlots, crPlots, ncvTest
library(leaps)       # regsubsets
library(broom)       # tidy/glance/augment

# --- Global options ----------------------------------------
options(scipen = 999)
set.seed(603)
theme_set(theme_minimal(base_size = 12))

# --- Paths --------------------------------------------------
path_data    <- "data"
path_output  <- "output"
path_figures <- file.path(path_output, "figures")
path_tables  <- file.path(path_output, "tables")

dir.create(path_figures, recursive = TRUE, showWarnings = FALSE)
dir.create(path_tables,  recursive = TRUE, showWarnings = FALSE)

# ============================================================
# Shared colour palette (add to 00_setup.R)
# ============================================================

# Web-friendly, colour-blind-safe palette
web_pal <- c(
  teal    = "#2A9D8F",   # response variable
  orange  = "#E76F51",   # negative / low
  yellow  = "#E9C46A",   # neutral / mid
  blue    = "#264653",   # dark accent
  sky     = "#4D9DE0",   # positive / high
  pink    = "#E15554",   # categorical accent
  purple  = "#7768AE",   # secondary accent
  green   = "#3BB273",   # categorical accent
  grey    = "#8D99AE"    # neutral
)

# Predictor colour mapping — one colour per predictor
predictor_cols <- c(
  valence          = "#E76F51",
  danceability     = "#2A9D8F",
  energy           = "#E9C46A",
  loudness         = "#264653",
  acousticness     = "#4D9DE0",
  instrumentalness = "#7768AE",
  speechiness      = "#3BB273",
  tempo            = "#E15554",
  duration_min     = "#8D99AE",
  popularity       = "#2A9D8F"
)

# Reusable ggplot theme for web output
theme_web <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title      = element_text(face = "bold", colour = "#264653"),
      plot.subtitle   = element_text(colour = "#8D99AE"),
      axis.title      = element_text(colour = "#264653"),
      axis.text       = element_text(colour = "#4A4E69"),
      strip.text      = element_text(face = "bold", colour = "#264653"),
      strip.background = element_rect(fill = "#F1FAEE", colour = NA),
      panel.grid.major = element_line(colour = "#E8E8E8"),
      panel.grid.minor = element_blank(),
      legend.position = "none"
    )
}

cat("Setup complete. Working directory:", getwd(), "\n")
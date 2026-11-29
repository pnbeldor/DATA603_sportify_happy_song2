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

cat("Setup complete. Working directory:", getwd(), "\n")
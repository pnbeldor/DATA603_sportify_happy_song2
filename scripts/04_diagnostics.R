# ============================================================
# 04_diagnostics.R
# ============================================================

clean       <- read.csv(file.path(path_data, "spotify_clean.csv"),
                        stringsAsFactors = TRUE)
final_model <- readRDS(file.path(path_data, "final_model.rds"))


# ============================================================
# Colourful diagnostic plots (add to 04_diagnostics.R)
# ============================================================

# Helper: coloured residual-vs-fitted with loess
colour_resid_fit <- function(model, title, file) {
  df <- data.frame(fitted = fitted(model), resid = resid(model))
  p <- ggplot(df, aes(x = fitted, y = resid)) +
    geom_point(alpha = 0.05, size = 0.6, colour = web_pal["teal"]) +
    geom_hline(yintercept = 0, colour = web_pal["orange"],
               linewidth = 0.8, linetype = "dashed") +
    geom_smooth(method = "loess", colour = web_pal["purple"],
                fill = web_pal["sky"], alpha = 0.2, se = TRUE) +
    labs(title = title,
         subtitle = "Points teal, zero line orange dashed, loess purple",
         x = "Fitted values", y = "Residuals") +
    theme_web()
  ggsave(file, p, width = 8, height = 5, dpi = 300)
}

# Helper: coloured Q-Q plot
colour_qq <- function(model, title, file) {
  df <- data.frame(resid = resid(model))
  p <- ggplot(df, aes(sample = resid)) +
    stat_qq(alpha = 0.15, size = 0.7, colour = web_pal["teal"]) +
    stat_qq_line(colour = web_pal["orange"], linewidth = 0.9) +
    labs(title = title,
         subtitle = "Points teal, reference line orange",
         x = "Theoretical quantiles", y = "Sample quantiles") +
    theme_web()
  ggsave(file, p, width = 6, height = 6, dpi = 300)
}

# Helper: coloured Cook's distance
colour_cooks <- function(model, n, title, file) {
  df <- data.frame(index = seq_len(n), cooksd = cooks.distance(model))
  df$flag <- df$cooksd > 4 / n
  p <- ggplot(df, aes(x = index, y = cooksd)) +
    geom_point(aes(colour = flag), alpha = 0.5, size = 0.6) +
    geom_hline(yintercept = 4 / n, colour = web_pal["orange"],
               linetype = "dashed", linewidth = 0.8) +
    scale_colour_manual(values = c(`FALSE` = web_pal["sky"],
                                   `TRUE`  = web_pal["orange"])) +
    labs(title = title,
         subtitle = "Orange points exceed the 4/n threshold",
         x = "Observation index", y = "Cook's D") +
    theme_web()
  ggsave(file, p, width = 9, height = 5, dpi = 300)
}

# --- Apply in 04_diagnostics.R (valence study) -------------
final_model <- readRDS(file.path(path_data, "final_model.rds"))
clean       <- read.csv(file.path(path_data, "spotify_clean.csv"),
                        stringsAsFactors = TRUE)

colour_resid_fit(final_model,
  "Residuals vs fitted — valence model",
  file.path(path_figures, "colour_resid_fit.png"))

colour_qq(final_model,
  "Normal Q-Q — valence model",
  file.path(path_figures, "colour_qq.png"))

colour_cooks(final_model, nrow(clean),
  "Cook's distance — valence model",
  file.path(path_figures, "colour_cooks.png"))
# 2x2 panel
png(file.path(path_figures, "diagnostics_panel.png"),
    width = 1100, height = 900)
par(mfrow = c(2, 2)); plot(final_model); dev.off()

# olsrr plots
colour_resid_fit(final_model,
                 "Residuals vs fitted — valence model",
                 file.path(path_figures, "ols_resid_fit.png"))

colour_qq(final_model,
          "Normal Q-Q — valence model",
          file.path(path_figures, "ols_qq.png"))


colour_cooks(final_model, nrow(clean),
             "Cook's distance — valence model",
             file.path(path_figures, "ols_cooksd.png"))

ols_plot_resid_hist(final_model)
ggsave(file.path(path_figures, "ols_resid_hist.png"),
       last_plot(), width = 7, height = 5, dpi = 300)


# Shapiro-Wilk on 5,000 subsample
set.seed(603)
resid_samp <- sample(resid(final_model), 5000)
print(shapiro.test(resid_samp))

# Heteroscedasticity
print(lmtest::bptest(final_model))
print(car::ncvTest(final_model))

# Autocorrelation / functional form
print(lmtest::dwtest(final_model))
print(lmtest::resettest(final_model, power = 2:3, type = "fitted"))

# VIF
vif_final <- car::vif(final_model)
print(vif_final)
vif_df <- data.frame(term = names(vif_final),
                     VIF  = as.numeric(vif_final))
write.csv(vif_df, file.path(path_tables, "final_vif.csv"),
          row.names = FALSE)

# Influential points
cooksd <- cooks.distance(final_model)
hatv   <- hatvalues(final_model)
stdres <- rstandard(final_model)
flag_cook <- cooksd > 4 / nrow(clean)
flag_hat  <- hatv > 2 * mean(hatv)
cat("Cook's D flags:", sum(flag_cook),
    "| High-leverage flags:", sum(flag_hat), "\n")

# Sensitivity refit
clean_trim <- clean[!flag_cook, ]
final_trim <- update(final_model, data = clean_trim)
cmp_trim <- data.frame(
  model = c("Final", "No influential"),
  r.squared     = c(summary(final_model)$r.squared,
                    summary(final_trim)$r.squared),
  adj.r.squared = c(summary(final_model)$adj.r.squared,
                    summary(final_trim)$adj.r.squared),
  sigma         = c(summary(final_model)$sigma,
                    summary(final_trim)$sigma),
  AIC = c(AIC(final_model), AIC(final_trim)),
  BIC = c(BIC(final_model), BIC(final_trim))
)
print(cmp_trim)
write.csv(cmp_trim, file.path(path_tables, "sensitivity_influential.csv"),
          row.names = FALSE)

# MASS::boxcox
clean_bc <- clean
clean_bc$valence_bc <- clean$valence + 1e-6
bc_model <- update(final_model, valence_bc ~ ., data = clean_bc)
png(file.path(path_figures, "boxcox.png"), width = 800, height = 600)
MASS::boxcox(bc_model, lambda = seq(-1, 2, 0.1), plotit = TRUE)
dev.off()

# Prediction-range check
fitted_vals <- fitted(final_model)
pct_out <- mean(fitted_vals < 0 | fitted_vals > 1)
cat("Fitted values outside [0,1]:", round(pct_out * 100, 2), "%\n")

# Verdict table
verdict <- data.frame(
  assumption         = c("Linearity", "Equal variance", "Normality",
                         "Autocorrelation", "Multicollinearity",
                         "Influential pts"),
  test               = c("resettest + crPlots", "bptest + ncvTest",
                         "QQ + Shapiro (n=5000)", "dwtest",
                         "car::vif", "Cook's D"),
  result             = rep("edit", 6)
)
write.csv(verdict, file.path(path_tables, "assumption_verdict.csv"),
          row.names = FALSE)

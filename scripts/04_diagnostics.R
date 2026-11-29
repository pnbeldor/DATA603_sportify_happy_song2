# ============================================================
# 04_diagnostics.R
# ============================================================

clean       <- read.csv(file.path(path_data, "spotify_clean.csv"),
                        stringsAsFactors = TRUE)
final_model <- readRDS(file.path(path_data, "final_model.rds"))

# 2x2 panel
png(file.path(path_figures, "diagnostics_panel.png"),
    width = 1100, height = 900)
par(mfrow = c(2, 2)); plot(final_model); dev.off()

# olsrr plots
ols_plot_resid_fit(final_model)
ggsave(file.path(path_figures, "ols_resid_fit.png"),
       last_plot(), width = 8, height = 5, dpi = 300)

ols_plot_resid_qq(final_model)
ggsave(file.path(path_figures, "ols_qq.png"),
       last_plot(), width = 6, height = 6, dpi = 300)

ols_plot_resid_hist(final_model)
ggsave(file.path(path_figures, "ols_resid_hist.png"),
       last_plot(), width = 7, height = 5, dpi = 300)

ols_plot_cooksd_bar(final_model)
ggsave(file.path(path_figures, "ols_cooksd.png"),
       last_plot(), width = 9, height = 5, dpi = 300)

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

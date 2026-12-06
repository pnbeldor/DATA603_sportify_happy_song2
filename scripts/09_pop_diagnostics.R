# ============================================================
# 09_pop_diagnostics.R
# Purpose: Vivid diagnostics for the popularity model.
# Output : output/figures/pop_colour_*.png,
#          output/tables/pop_final_vif.csv,
#          pop_sensitivity_influential.csv,
#          pop_assumption_verdict.csv
# ============================================================

#source("00_setup_pop.R")
library(ggplot2); library(MASS); library(lmtest); library(car); library(olsrr)

clean       <- read.csv(file.path(path_data, "spotify_clean_pop.csv"),
                        stringsAsFactors = TRUE)
final_model <- readRDS(file.path(path_data, "pop_final_model.rds"))

# ---- 1. 2x2 base panel (for reference) -------------------
png(file.path(path_figures, "pop_diagnostics_panel.png"),
    width = 1100, height = 900)
par(mfrow = c(2, 2)); plot(final_model); dev.off()

# ---- 2. Vivid residual vs fitted -------------------------
df_rf <- data.frame(fitted = fitted(final_model),
                    resid  = resid(final_model))
p_rf <- ggplot(df_rf, aes(x = fitted, y = resid)) +
  geom_point(alpha = 0.06, size = 0.7, colour = vivid["teal"]) +
  geom_hline(yintercept = 0, colour = vivid["pink"],
             linewidth = 0.9, linetype = "dashed") +
  geom_smooth(method = "loess", colour = vivid["indigo"],
              fill = vivid["gold"], alpha = 0.25, se = TRUE) +
  labs(title = "Residuals vs fitted — popularity",
       subtitle = "Teal points, pink zero line, indigo loess",
       x = "Fitted values", y = "Residuals") +
  theme_vivid()
ggsave(file.path(path_figures, "pop_colour_resid_fit.png"), p_rf,
       width = 8, height = 5, dpi = 300)

# ---- 3. Vivid Q-Q -----------------------------------------
df_qq <- data.frame(resid = resid(final_model))
p_qq <- ggplot(df_qq, aes(sample = resid)) +
  stat_qq(alpha = 0.15, size = 0.7, colour = vivid["teal"]) +
  stat_qq_line(colour = vivid["pink"], linewidth = 0.9) +
  labs(title = "Normal Q-Q — popularity",
       subtitle = "Teal points, pink reference line",
       x = "Theoretical quantiles", y = "Sample quantiles") +
  theme_vivid()
ggsave(file.path(path_figures, "pop_colour_qq.png"), p_qq,
       width = 6, height = 6, dpi = 300)

# ---- 4. Vivid Cook's distance ----------------------------
df_cook <- data.frame(index = seq_len(nrow(clean)),
                      cooksd = cooks.distance(final_model))
df_cook$flag <- df_cook$cooksd > 4 / nrow(clean)
p_cook <- ggplot(df_cook, aes(x = index, y = cooksd)) +
  geom_point(aes(colour = flag), alpha = 0.5, size = 0.6) +
  geom_hline(yintercept = 4 / nrow(clean), colour = vivid["pink"],
             linetype = "dashed", linewidth = 0.9) +
  scale_colour_manual(values = c(`FALSE` = vivid["sky"],
                                 `TRUE`  = vivid["coral"])) +
  labs(title = "Cook's distance — popularity",
       subtitle = "Coral points exceed the 4/n threshold",
       x = "Observation index", y = "Cook's D") +
  theme_vivid()
ggsave(file.path(path_figures, "pop_colour_cooks.png"), p_cook,
       width = 9, height = 5, dpi = 300)

# ---- 5. Formal tests -------------------------------------
set.seed(603)
resid_samp <- sample(resid(final_model), 5000)
print(shapiro.test(resid_samp))
print(lmtest::bptest(final_model))
print(car::ncvTest(final_model))
print(lmtest::dwtest(final_model))
print(lmtest::resettest(final_model, power = 2:3, type = "fitted"))

# ---- 6. VIF ----------------------------------------------
vif_final <- car::vif(final_model)
print(vif_final)
vif_df <- data.frame(term = names(vif_final),
                     VIF  = as.numeric(vif_final))
write.csv(vif_df, file.path(path_tables, "pop_final_vif.csv"),
          row.names = FALSE)

# ---- 7. Influence sensitivity ----------------------------
flag_cook <- cooks.distance(final_model) > 4 / nrow(clean)
cat("Cook's D flags:", sum(flag_cook), "\n")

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
write.csv(cmp_trim, file.path(path_tables, "pop_sensitivity_influential.csv"),
          row.names = FALSE)

# ---- 8. Box-Cox ------------------------------------------
clean_bc <- clean
clean_bc$popularity_bc <- clean$popularity + 1
bc_model <- update(final_model, popularity_bc ~ ., data = clean_bc)
png(file.path(path_figures, "pop_boxcox.png"),
    width = 800, height = 600)
MASS::boxcox(bc_model, lambda = seq(-2, 3, 0.1), plotit = TRUE)
dev.off()

# ---- 9. Prediction range ---------------------------------
fitted_vals <- fitted(final_model)
pct_out <- mean(fitted_vals < 0 | fitted_vals > 100)
cat("Fitted values outside [0,100]:",
    round(pct_out * 100, 2), "%\n")

# ---- 10. Verdict table -----------------------------------
verdict <- data.frame(
  assumption = c("Linearity", "Equal variance", "Normality",
                 "Autocorrelation", "Multicollinearity",
                 "Influential pts"),
  test = c("resettest + crPlots", "bptest + ncvTest",
           "QQ + Shapiro (n=5000)", "dwtest",
           "car::vif", "Cook's D"),
  result = rep("edit", 6)
)
write.csv(verdict, file.path(path_tables, "pop_assumption_verdict.csv"),
          row.names = FALSE)

cat("Vivid diagnostics complete.\n")

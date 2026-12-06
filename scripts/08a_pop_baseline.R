# ============================================================
# 08a_pop_baseline.R
# Purpose: Full first-order popularity model + VIF + std coefs.
# Output : data/pop_full_model.rds,
#          output/tables/pop_full_*.csv
# ============================================================

#source("00_setup_pop.R")
library(car)

clean <- read.csv(file.path(path_data, "spotify_clean_pop.csv"),
                  stringsAsFactors = TRUE)

# ---- 1. Fit full model -------------------------------------
full_model <- lm(
  popularity ~ valence + danceability + energy + loudness +
    acousticness + instrumentalness + speechiness + tempo +
    duration_min + mode_f + explicit_f,
  data = clean
)
summary(full_model)

# ---- 2. Coefficient table ---------------------------------
coef_tbl <- as.data.frame(summary(full_model)$coefficients)
coef_tbl$term <- rownames(coef_tbl)
rownames(coef_tbl) <- NULL
coef_tbl <- coef_tbl[, c("term", "Estimate", "Std. Error",
                         "t value", "Pr(>|t|)")]
ci <- confint(full_model)
coef_tbl$ci_low  <- ci[, 1]
coef_tbl$ci_high <- ci[, 2]
print(coef_tbl)
write.csv(coef_tbl, file.path(path_tables, "pop_full_model_coefs.csv"),
          row.names = FALSE)

# ---- 3. Fit statistics ------------------------------------
fit_tbl <- data.frame(
  r.squared     = summary(full_model)$r.squared,
  adj.r.squared = summary(full_model)$adj.r.squared,
  rmse          = sqrt(mean(resid(full_model)^2)),
  AIC           = AIC(full_model),
  BIC           = BIC(full_model),
  df            = full_model$df,
  df.residual   = df.residual(full_model),
  n             = nobs(full_model)
)
print(fit_tbl)
write.csv(fit_tbl, file.path(path_tables, "pop_full_model_fit.csv"),
          row.names = FALSE)

# ---- 4. Overall F -----------------------------------------
fstat <- summary(full_model)$fstatistic
p_f <- pf(fstat[1], fstat[2], fstat[3], lower.tail = FALSE)
cat("Overall F:", round(fstat[1], 2),
    "df:", fstat[2], "/", fstat[3],
    "p =", format.pval(p_f), "\n")

# ---- 5. VIF ------------------------------------------------
vif_tbl <- car::vif(full_model)
print(vif_tbl)
vif_df <- data.frame(term = names(vif_tbl),
                     VIF  = as.numeric(vif_tbl))
write.csv(vif_df, file.path(path_tables, "pop_full_model_vif.csv"),
          row.names = FALSE)

# ---- 6. Standardized coefficients -------------------------
clean_std <- clean
num_cols <- c("popularity", "valence", "danceability", "energy",
              "loudness", "acousticness", "instrumentalness",
              "speechiness", "tempo", "duration_min")
for (v in num_cols) clean_std[[v]] <- as.numeric(scale(clean[[v]]))

std_model <- lm(
  popularity ~ valence + danceability + energy + loudness +
    acousticness + instrumentalness + speechiness + tempo +
    duration_min + mode_f + explicit_f,
  data = clean_std
)
std_tbl <- as.data.frame(summary(std_model)$coefficients)
std_tbl$term <- rownames(std_tbl)
std_tbl <- std_tbl[std_tbl$term != "(Intercept)", ]
std_tbl <- std_tbl[order(-abs(std_tbl$Estimate)), ]
print(std_tbl)
write.csv(std_tbl, file.path(path_tables, "pop_full_model_std_coefs.csv"),
          row.names = FALSE)

# ---- 7. Save model ----------------------------------------
saveRDS(full_model, file.path(path_data, "pop_full_model.rds"))
cat("Saved data/pop_full_model.rds\n")
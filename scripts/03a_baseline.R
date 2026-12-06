# ============================================================
# 03a_baseline.R
# ============================================================

# library(tydiverse)
library(knitr)
library(broom)
library(car)
library(MASS)
library(leaps)
#library(coorplot)
library(GGally)
library(lmtest)
library(sandwich)
library(olsrr)
library(ggplot2)
options(scipen = -1)


clean <- read.csv(file.path(path_data, "spotify_clean.csv"),
                  stringsAsFactors = FALSE)

# Check levels of each factor
str(clean$mode_f)
str(clean$explicit_f)

# Count rows per level
table(clean$explicit_f)


full_model <- lm(
  valence ~ danceability + energy + loudness + acousticness +
    instrumentalness + speechiness + tempo + duration_min +
    mode_f + explicit_f,
  data = clean
)
summary(full_model)

# Coefficient table
coef_tbl <- as.data.frame(summary(full_model)$coefficients)
coef_tbl$term <- rownames(coef_tbl)
rownames(coef_tbl) <- NULL
coef_tbl <- coef_tbl[, c("term", "Estimate", "Std. Error",
                         "t value", "Pr(>|t|)")]
ci <- confint(full_model)
coef_tbl$ci_low  <- ci[, 1]
coef_tbl$ci_high <- ci[, 2]
print(coef_tbl)
write.csv(coef_tbl, file.path(path_tables, "full_model_coefs.csv"),
          row.names = FALSE)

# Fit statistics
r2      <- summary(full_model)$r.squared
adj_r2  <- summary(full_model)$adj.r.squared
rmse    <- sqrt(mean(resid(full_model)^2))
fit_tbl <- data.frame(r.squared = r2,
                      adj.r.squared = adj_r2,
                      rmse = rmse,
                      AIC = AIC(full_model),
                      BIC = BIC(full_model),
                      df = full_model$df,
                      df.residual = df.residual(full_model),
                      n = nobs(full_model))
print(fit_tbl)
write.csv(fit_tbl, file.path(path_tables, "full_model_fit.csv"),
          row.names = FALSE)

# Overall F
fstat <- summary(full_model)$fstatistic
p_f   <- pf(fstat[1], fstat[2], fstat[3], lower.tail = FALSE)
cat("Overall F:", round(fstat[1], 2),
    "df:", fstat[2], "/", fstat[3],
    "p =", format.pval(p_f), "\n")

# VIF
vif_tbl <- car::vif(full_model)
print(vif_tbl)
vif_df <- data.frame(term = names(vif_tbl),
                     VIF  = as.numeric(vif_tbl))
write.csv(vif_df, file.path(path_tables, "full_model_vif.csv"),
          row.names = FALSE)

# Standardized coefficients
clean_std <- clean
for (v in num_vars <- c("valence", "danceability", "energy", "loudness",
                        "acousticness", "instrumentalness", "speechiness",
                        "tempo", "duration_min")) {
  clean_std[[v]] <- as.numeric(scale(clean[[v]]))
}
std_model <- lm(
  valence ~ danceability + energy + loudness + acousticness +
    instrumentalness + speechiness + tempo + duration_min +
    mode_f + explicit_f,
  data = clean_std
)
std_tbl <- as.data.frame(summary(std_model)$coefficients)
std_tbl$term <- rownames(std_tbl)
std_tbl <- std_tbl[std_tbl$term != "(Intercept)", ]
std_tbl <- std_tbl[order(-abs(std_tbl$Estimate)), ]
print(std_tbl)
write.csv(std_tbl, file.path(path_tables, "full_model_std_coefs.csv"),
          row.names = FALSE)

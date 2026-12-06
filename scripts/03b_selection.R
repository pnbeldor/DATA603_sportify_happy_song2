# ============================================================
# 03b_selection.R
# ============================================================

clean <- read.csv(file.path(path_data, "spotify_clean.csv"),
                  stringsAsFactors = TRUE)

full_model <- lm(
  valence ~ danceability + energy + loudness + acousticness +
    instrumentalness + speechiness + tempo + duration_min +
    mode_f + explicit_f,
  data = clean
)

# Partial F via lrtest
reduced_test <- update(full_model, . ~ . - speechiness - instrumentalness)
print(lmtest::lrtest(reduced_test, full_model))

# olsrr stepwise
step_both <- olsrr::ols_step_both_p(full_model, pent = 0.05,
                                    prem = 0.05, details = FALSE)
print(step_both)

step_both_aic <- olsrr::ols_step_both_aic(full_model)
print(step_both_aic)

# BIC stepwise
step_bic <- step(full_model, direction = "both",
                 k = log(nrow(clean)), trace = 0)
cat("BIC formula:\n"); print(formula(step_bic))



# # Best subsets with leaps
# X <- model.matrix(valence ~ danceability + energy + loudness +
#                     acousticness + instrumentalness + speechiness +
#                     tempo + duration_min + mode_f + explicit_f,
#                   data = clean)[, -1]
# y <- clean$valence
# 
# best_sub <- regsubsets(x = X, y = y, nvmax = ncol(X),
#                        method = "exhaustive")
# bs_sum <- summary(best_sub)
# print(bs_sum$which)
# 
# bs_which <- as.data.frame(bs_sum$which)
# bs_which$size <- 1:ncol(X)
# write.csv(bs_which,
#           file.path(path_tables, "best_subsets_which.csv"),
#           row.names = FALSE)
# 
# bs_crit <- data.frame(size  = 1:ncol(X),
#                       adjr2 = bs_sum$adjr2,
#                       cp    = bs_sum$cp,
#                       bic   = bs_sum$bic)
# write.csv(bs_crit,
#           file.path(path_tables, "best_subsets_criteria.csv"),
#           row.names = FALSE)
# 
# # Best-subsets plot (leaps built-in)
# png(file.path(path_figures, "best_subsets.png"),
#     width = 1000, height = 800)
# par(mfrow = c(2, 2))
# plot(best_sub, scale = "adjr2", main = "Adjusted R2")
# plot(best_sub, scale = "Cp",    main = "Cp")
# plot(best_sub, scale = "bic",   main = "BIC")
# plot(best_sub, scale = "r2",    main = "R2")
# dev.off()
# 
# # Build best-subsets model
# best_size  <- which.min(bs_sum$bic)
# best_terms <- colnames(X)[bs_sum$which[best_size, -1]]
# cat("Best-subsets (min BIC) terms:",
#     paste(best_terms, collapse = ", "), "\n")
# m_bs <- lm(as.formula(paste("valence ~",
#                             paste(best_terms, collapse = " + "))),
#            data = clean)
# 
# # Comparison table
# m_full  <- full_model
# m_pstep <- step_both$model
# m_aic   <- step_both_aic$model
# m_bic   <- step_bic
# 
# cmp <- data.frame(
#   model         = c("Full", "olsrr stepwise (p)",
#                     "olsrr stepwise (AIC)", "step() BIC",
#                     "Best subsets (BIC)"),
#   r.squared     = c(summary(m_full)$r.squared,
#                     summary(m_pstep)$r.squared,
#                     summary(m_aic)$r.squared,
#                     summary(m_bic)$r.squared,
#                     summary(m_bs)$r.squared),
#   adj.r.squared = c(summary(m_full)$adj.r.squared,
#                     summary(m_pstep)$adj.r.squared,
#                     summary(m_aic)$adj.r.squared,
#                     summary(m_bic)$adj.r.squared,
#                     summary(m_bs)$adj.r.squared),
#   sigma         = c(summary(m_full)$sigma,
#                     summary(m_pstep)$sigma,
#                     summary(m_aic)$sigma,
#                     summary(m_bic)$sigma,
#                     summary(m_bs)$sigma),
#   AIC           = c(AIC(m_full), AIC(m_pstep), AIC(m_aic),
#                     AIC(m_bic), AIC(m_bs)),
#   BIC           = c(BIC(m_full), BIC(m_pstep), BIC(m_aic),
#                     BIC(m_bic), BIC(m_bs)),
#   df            = c(m_full$df, m_pstep$df, m_aic$df,
#                     m_bic$df, m_bs$df),
#   df.residual   = c(df.residual(m_full), df.residual(m_pstep),
#                     df.residual(m_aic), df.residual(m_bic),
#                     df.residual(m_bs))
# )
# print(cmp)
# write.csv(cmp, file.path(path_tables, "model_comparison.csv"),
#           row.names = FALSE)
# 




# Build the design matrix (one dummy per non-reference level)
formula_full <- valence ~ danceability + energy + loudness +
  acousticness + instrumentalness + speechiness + tempo +
  duration_min + mode_f + explicit_f

X <- model.matrix(formula_full, data = clean)[, -1, drop = FALSE]
y <- clean$valence

best_sub <- regsubsets(x = X, y = y, nvmax = ncol(X),
                       method = "exhaustive")
bs_sum <- summary(best_sub)
print(bs_sum$which)

# ---- Map dummy column names back to original variable names ----
# model.matrix names factor dummies as <var><level>, e.g.
#   mode_fmajor, explicit_fYes, explicit_fUnknown
# We strip the trailing level to recover the original predictor.
base_vars <- attr(terms(formula_full), "term.labels")   # original names
dummy_names <- colnames(X)

# For each dummy, find which base variable it belongs to
map_dummy_to_var <- function(dummy, base_vars) {
  # exact match first (numeric predictors)
  if (dummy %in% base_vars) return(dummy)
  # otherwise, find the base var that is a prefix of the dummy
  hits <- base_vars[sapply(base_vars, function(b) startsWith(dummy, b))]
  if (length(hits) == 0) return(NA_character_)
  hits[which.max(nchar(hits))]   # longest match wins (avoids partial)
}

dummy_to_var <- sapply(dummy_names, map_dummy_to_var,
                       base_vars = base_vars, USE.NAMES = FALSE)
cat("Dummy -> variable mapping:\n")
print(data.frame(dummy = dummy_names, variable = dummy_to_var))

# ---- Best-subsets model chosen by minimum BIC ----
best_size <- which.min(bs_sum$bic)
selected_dummies <- colnames(X)[bs_sum$which[best_size, -1]]
selected_vars    <- unique(na.omit(dummy_to_var[
  match(selected_dummies, dummy_names)]))

cat("Selected dummies at size", best_size, ":",
    paste(selected_dummies, collapse = ", "), "\n")
cat("Mapped back to variables:",
    paste(selected_vars, collapse = ", "), "\n")

# ---- Rebuild formula using ORIGINAL variable names ----
m_bs <- lm(as.formula(paste("valence ~",
                            paste(selected_vars, collapse = " + "))),
           data = clean)
summary(m_bs)


# Comparison table
m_full  <- full_model
m_pstep <- step_both$model
m_aic   <- step_both_aic$model
m_bic   <- step_bic

cmp <- data.frame(
  model         = c("Full", "olsrr stepwise (p)",
                    "olsrr stepwise (AIC)", "step() BIC",
                    "Best subsets (BIC)"),
  r.squared     = c(summary(m_full)$r.squared,
                    summary(m_pstep)$r.squared,
                    summary(m_aic)$r.squared,
                    summary(m_bic)$r.squared,
                    summary(m_bs)$r.squared),
  adj.r.squared = c(summary(m_full)$adj.r.squared,
                    summary(m_pstep)$adj.r.squared,
                    summary(m_aic)$adj.r.squared,
                    summary(m_bic)$adj.r.squared,
                    summary(m_bs)$adj.r.squared),
  sigma         = c(summary(m_full)$sigma,
                    summary(m_pstep)$sigma,
                    summary(m_aic)$sigma,
                    summary(m_bic)$sigma,
                    summary(m_bs)$sigma),
  AIC           = c(AIC(m_full), AIC(m_pstep), AIC(m_aic),
                    AIC(m_bic), AIC(m_bs)),
  BIC           = c(BIC(m_full), BIC(m_pstep), BIC(m_aic),
                    BIC(m_bic), BIC(m_bs)),
  df            = c(m_full$df, m_pstep$df, m_aic$df,
                    m_bic$df, m_bs$df),
  df.residual   = c(df.residual(m_full), df.residual(m_pstep),
                    df.residual(m_aic), df.residual(m_bic),
                    df.residual(m_bs))
)
print(cmp)
write.csv(cmp, file.path(path_tables, "model_comparison.csv"),
          row.names = FALSE)





# Save chosen reduced model
final_reduced <- m_bic
saveRDS(final_reduced, file.path(path_data, "final_reduced.rds"))

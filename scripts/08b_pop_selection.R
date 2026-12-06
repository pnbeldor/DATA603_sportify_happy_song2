# ============================================================
# 08b_pop_selection.R
# Purpose: Stepwise, BIC, best subsets for popularity.
# Output : data/pop_final_reduced.rds,
#          output/tables/pop_model_comparison.csv
# ============================================================

#source("00_setup_pop.R")
library(olsrr); library(lmtest); library(leaps)

clean <- read.csv(file.path(path_data, "spotify_clean_pop.csv"),
                  stringsAsFactors = TRUE)

full_model <- lm(
  popularity ~ valence + danceability + energy + loudness +
    acousticness + instrumentalness + speechiness + tempo +
    duration_min + mode_f + explicit_f,
  data = clean
)

# ---- 1. Partial F-test (lrtest) ---------------------------
reduced_test <- update(full_model, . ~ . - speechiness - instrumentalness)
print(lmtest::lrtest(reduced_test, full_model))

# ---- 2. Stepwise via olsrr --------------------------------
step_both <- olsrr::ols_step_both_p(full_model, pent = 0.05,
                                    prem = 0.05, details = FALSE)
step_aic  <- olsrr::ols_step_both_aic(full_model)
step_bic  <- step(full_model, direction = "both",
                  k = log(nrow(clean)), trace = 0)
cat("BIC formula:\n"); print(formula(step_bic))

# ---- 3. Best subsets (factor-safe) -----------------------
formula_full <- popularity ~ valence + danceability + energy +
  loudness + acousticness + instrumentalness + speechiness +
  tempo + duration_min + mode_f + explicit_f

X <- model.matrix(formula_full, data = clean)[, -1, drop = FALSE]
y <- clean$popularity

best_sub <- regsubsets(x = X, y = y, nvmax = ncol(X),
                       method = "exhaustive")
bs_sum <- summary(best_sub)
print(bs_sum$which)

bs_which <- as.data.frame(bs_sum$which)
bs_which$size <- 1:ncol(X)
write.csv(bs_which,
          file.path(path_tables, "pop_best_subsets_which.csv"),
          row.names = FALSE)

bs_crit <- data.frame(size  = 1:ncol(X),
                      adjr2 = bs_sum$adjr2,
                      cp    = bs_sum$cp,
                      bic   = bs_sum$bic)
write.csv(bs_crit,
          file.path(path_tables, "pop_best_subsets_criteria.csv"),
          row.names = FALSE)

png(file.path(path_figures, "pop_best_subsets.png"),
    width = 1000, height = 800)
par(mfrow = c(2, 2))
plot(best_sub, scale = "adjr2", main = "Adjusted R2")
plot(best_sub, scale = "Cp",    main = "Cp")
plot(best_sub, scale = "bic",   main = "BIC")
plot(best_sub, scale = "r2",    main = "R2")
dev.off()

# ---- 4. Map dummies back to factors ----------------------
base_vars   <- attr(terms(formula_full), "term.labels")
dummy_names <- colnames(X)

map_dummy_to_var <- function(dummy, base_vars) {
  if (dummy %in% base_vars) return(dummy)
  hits <- base_vars[sapply(base_vars, function(b) startsWith(dummy, b))]
  if (length(hits) == 0) return(NA_character_)
  hits[which.max(nchar(hits))]
}
dummy_to_var <- sapply(dummy_names, map_dummy_to_var,
                       base_vars = base_vars, USE.NAMES = FALSE)

best_size        <- which.min(bs_sum$bic)
selected_dummies <- colnames(X)[bs_sum$which[best_size, -1]]
selected_vars    <- unique(na.omit(dummy_to_var[
  match(selected_dummies, dummy_names)]))

cat("Best-subsets terms:",
    paste(selected_vars, collapse = ", "), "\n")

m_bs <- lm(as.formula(paste("popularity ~",
                            paste(selected_vars, collapse = " + "))),
           data = clean)

# ---- 5. Comparison table ---------------------------------
m_full  <- full_model
m_pstep <- step_both$model
m_aic   <- step_aic$model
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
  AIC = c(AIC(m_full), AIC(m_pstep), AIC(m_aic), AIC(m_bic), AIC(m_bs)),
  BIC = c(BIC(m_full), BIC(m_pstep), BIC(m_aic), BIC(m_bic), BIC(m_bs)),
  df  = c(m_full$df, m_pstep$df, m_aic$df, m_bic$df, m_bs$df),
  df.residual = c(df.residual(m_full), df.residual(m_pstep),
                  df.residual(m_aic), df.residual(m_bic),
                  df.residual(m_bs))
)
print(cmp)
write.csv(cmp, file.path(path_tables, "pop_model_comparison.csv"),
          row.names = FALSE)

saveRDS(m_bic, file.path(path_data, "pop_final_reduced.rds"))
cat("Saved data/pop_final_reduced.rds\n")
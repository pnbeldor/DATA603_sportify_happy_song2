# ============================================================
# 03c_interactions.R
# ============================================================

clean         <- read.csv(file.path(path_data, "spotify_clean.csv"),
                          stringsAsFactors = TRUE)
final_reduced <- readRDS(file.path(path_data, "final_reduced.rds"))

# Candidate models
int1 <- update(final_reduced, . ~ . + danceability:mode_f)
int2 <- update(final_reduced, . ~ . + energy:mode_f)
int3 <- update(final_reduced, . ~ . + tempo:mode_f)
int4 <- update(final_reduced, . ~ . + danceability:energy)
quad1 <- update(final_reduced, . ~ . + I(tempo^2))
quad2 <- update(final_reduced, . ~ . + I(energy^2))
quad3 <- update(final_reduced, . ~ . + I(loudness^2))

# lrtest helper (no pipe)
test_lr <- function(small, big, label) {
  a <- lmtest::lrtest(small, big)
  df_diff <- a$`#Df`[2] - a$`#Df`[1]
  pval    <- a$`Pr(>Chisq)`[2]
  data.frame(term   = label,
             Chisq  = round(a$Chisq[2], 3),
             df     = df_diff,
             p      = signif(pval, 4),
             decision = ifelse(pval < 0.05, "keep", "drop"))
}

tests <- rbind(
  test_lr(final_reduced, int1,  "danceability:mode_f"),
  test_lr(final_reduced, int2,  "energy:mode_f"),
  test_lr(final_reduced, int3,  "tempo:mode_f"),
  test_lr(final_reduced, int4,  "danceability:energy"),
  test_lr(final_reduced, quad1, "I(tempo^2)"),
  test_lr(final_reduced, quad2, "I(energy^2)"),
  test_lr(final_reduced, quad3, "I(loudness^2)")
)
print(tests)
write.csv(tests, file.path(path_tables, "interaction_terms.csv"),
          row.names = FALSE)

# car::Anova type II on augmented model
aug_model <- lm(
  valence ~ danceability + energy + loudness + acousticness +
    instrumentalness + speechiness + tempo + duration_min +
    mode_f + explicit_f +
    danceability:mode_f + energy:mode_f + tempo:mode_f +
    danceability:energy + I(tempo^2) + I(energy^2) + I(loudness^2),
  data = clean
)
print(car::Anova(aug_model, type = "II"))

# Assemble final model
keep_terms <- tests$term[tests$decision == "keep"]
cat("Keeping:", paste(keep_terms, collapse = ", "), "\n")

final_formula <- formula(final_reduced)
for (term in keep_terms) {
  final_formula <- update(final_formula, paste(". ~ . +", term))
}
final_model <- lm(final_formula, data = clean)
summary(final_model)
saveRDS(final_model, file.path(path_data, "final_model.rds"))

# car partial-residual and cr plots
png(file.path(path_figures, "avplots_final.png"),

        width = 1200, height = 900)
car::avPlots(final_model)
dev.off()

# png(file.path(path_figures, "crplots_final.png"),
#     width = 1200, height = 900)
# car::crPlots(final_model, terms = ~ tempo + energy)
# dev.off()

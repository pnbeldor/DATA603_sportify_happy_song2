# ============================================================
# 05_interpretation.R
# ============================================================

final_model <- readRDS(file.path(path_data, "final_model.rds"))
clean       <- read.csv(file.path(path_data, "spotify_clean.csv"),
                        stringsAsFactors = TRUE)

# Final coefficients with CI
final_coefs <- as.data.frame(summary(final_model)$coefficients)
final_coefs$term <- rownames(final_coefs)
rownames(final_coefs) <- NULL
ci <- confint(final_model)
final_coefs$ci_low  <- ci[, 1]
final_coefs$ci_high <- ci[, 2]
print(final_coefs)
write.csv(final_coefs, file.path(path_tables, "final_coefs.csv"),
          row.names = FALSE)

# Standardized coefficients
num_cols <- c("valence", "danceability", "energy", "loudness",
              "acousticness", "instrumentalness", "speechiness",
              "tempo", "duration_min")
clean_std <- clean
for (v in num_cols) {
  clean_std[[v]] <- as.numeric(scale(clean[[v]]))
}
std_final <- update(final_model, data = clean_std)
std_tbl <- as.data.frame(summary(std_final)$coefficients)
std_tbl$term <- rownames(std_tbl)
std_tbl <- std_tbl[std_tbl$term != "(Intercept)", ]
std_tbl <- std_tbl[order(-abs(std_tbl$Estimate)), ]
print(std_tbl)
write.csv(std_tbl, file.path(path_tables, "final_std_coefs.csv"),
          row.names = FALSE)

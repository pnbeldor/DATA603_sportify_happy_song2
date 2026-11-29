# ============================================================
# 01_cleaning.R
# ============================================================

raw <- read.csv(file.path(path_data, "spotify_tracks.csv"),
                stringsAsFactors = FALSE)

cat("Raw dimensions:", nrow(raw), "x", ncol(raw), "\n")
str(raw)
head(raw)

# Missing values
na_counts <- colSums(is.na(raw))
print(na_counts[na_counts > 0])

clean <- na.omit(raw)
cat("Rows after na.omit:", nrow(clean), "\n")

# Deduplicate
if ("track_id" %in% names(clean)) {
  clean <- clean[!duplicated(clean$track_id), ]
} else {
  clean <- clean[!duplicated(paste(clean$track_name, clean$artists)), ]
}
cat("Rows after dedup:", nrow(clean), "\n")

# Recode
clean$duration_min <- clean$duration_ms / 60000
clean$mode_f       <- factor(clean$mode, levels = c(0, 1),
                             labels = c("minor", "major"))
clean$explicit_f   <- factor(clean$explicit, levels = c(FALSE, TRUE),
                             labels = c("No", "Yes"))

# Keep modelling columns
keep_cols <- c("valence", "danceability", "energy", "loudness",
               "acousticness", "instrumentalness", "speechiness",
               "tempo", "duration_min", "mode_f", "explicit_f")
clean <- clean[, keep_cols]

# Sanity checks
stopifnot(all(clean$valence >= 0 & clean$valence <= 1))
stopifnot(all(clean$loudness <= 0))
stopifnot(all(clean$tempo > 0))
cat("Range checks passed.\n")

summary(clean)
write.csv(clean, file.path(path_data, "spotify_clean.csv"),
          row.names = FALSE)
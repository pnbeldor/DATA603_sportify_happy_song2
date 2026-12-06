# ============================================================
# 01_cleaning.R
# ============================================================

raw <- read.csv(file.path(path_data, "sportify_tracks_dataset.csv"),
                stringsAsFactors = FALSE)

cat("Raw dimensions:", nrow(raw), "x", ncol(raw), "\n")
str(raw)
head(raw)

# Missing values
na_counts <- colSums(is.na(raw))
print(na_counts[na_counts > 0])

clean <- na.omit(raw)
cat("Rows after na.omit:", nrow(clean), "\n")

# De-duplicate
if ("track_id" %in% names(clean)) {
  clean <- clean[!duplicated(clean$track_id), ]
} else {
  clean <- clean[!duplicated(paste(clean$track_name, clean$artists)), ]
}
cat("Rows after dedup:", nrow(clean), "\n")

unique(raw$explicit)

class(raw$mode)
unique(raw$mode)

# Recode
clean$duration_min <- clean$duration_ms / 60000
clean$mode_f       <- factor(clean$mode, levels = c(0, 1),
                             labels = c("minor", "major"))
clean$explicit_f   <- factor(clean$explicit, levels = c("False", "True"),
                             labels = c("No", "Yes"))

# Keep modelling columns
keep_cols <- c("valence", "danceability", "energy", "loudness",
               "acousticness", "instrumentalness", "speechiness",
               "tempo", "duration_min", "mode_f", "explicit_f")
clean <- clean[, keep_cols]

cat("\nFinal columns: ", paste(names(clean), collapse = ". "), "\n")

# Sanity checks
stopifnot(all(clean$valence >= 0 & clean$valence <= 1))

#loudness: a few tracks > 0 db in raw sportify data
n_bad_loud <- sum(clean$loudness > 0, na.rm = TRUE)

cat("Loudness > 0 dB: ", n_bad_loud,
    sprintf("%.4f%%)", 100 * n_bad_loud / nrow(clean)), "\n")

cat("Loudness range: [", round(min(clean$loudness), 3), ", ",
    round(max(clean$loudness), 3), "] dB (continous)\n")

# tempo: a few tracks == 0 BPM (no detectable beat)
n_zero_tempo <- sum(clean$tempo == 0, na.rm = TRUE)
n_neg_tempo <- sum(clean$tempo < 0, na.rm = TRUE)

n_neg_tempo

cat("Tempo == 0 BPM: ", n_zero_tempo,
    sprintf("%.4f%%)", 100 * n_zero_tempo / nrow(clean)), "\n")


cat("Tempo < 0 BPM: ", n_neg_tempo,
    sprintf("%.4f%%)", 100 * n_neg_tempo / nrow(clean)), "\n")


cat("Tempo range: [", round(min(clean$tempo), 3), ", ",
    round(max(clean$tempo), 3), "] BPM (continous)\n")

stopifnot(all(clean$tempo >= 0))

cat("Range checks passed.\n")

str(clean)
summary(clean)
write.csv(clean, file.path(path_data, "spotify_clean.csv"),
          row.names = FALSE)
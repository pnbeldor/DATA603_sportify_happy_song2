# ============================================================
# 06_pop_cleaning.R
# Purpose: Build the popularity analysis dataset.
# Input : data/spotify_tracks.csv
# Output: data/spotify_clean_pop.csv
# ============================================================

source("C:/Developement/DATA603_sportify_happy_song2/scripts/00_setup_pop.R")

# --- 1. Import ----------------------------------------------
raw <- read.csv(file.path(path_data, "sportify_tracks_dataset.csv"),
                stringsAsFactors = FALSE)
cat("Raw:", nrow(raw), "x", ncol(raw), "\n")

# --- 2. Model variables -------------------------------------
model_vars <- c("popularity", "valence", "danceability", "energy",
                "loudness", "acousticness", "instrumentalness",
                "speechiness", "tempo", "duration_ms",
                "mode", "explicit")

cat("NA counts in model vars:\n")
print(colSums(is.na(raw[, model_vars])))

# --- 3. Complete cases on model vars only -------------------
clean <- raw[complete.cases(raw[, model_vars]), ]
cat("After complete.cases:", nrow(clean), "\n")

# --- 4. Deduplicate -----------------------------------------
if ("track_id" %in% names(clean)) {
  clean <- clean[!duplicated(clean$track_id), ]
} else {
  clean <- clean[!duplicated(paste(clean$track_name, clean$artists)), ]
}
cat("After dedup:", nrow(clean), "\n")

# --- 5. Duration in minutes ---------------------------------
clean$duration_min <- clean$duration_ms / 60000

# --- 6. Recode categoricals --------------------------------
# explicit: keep NA as "Unknown"
exp_chr <- as.character(clean$explicit)
exp_chr[is.na(exp_chr)] <- "Unknown"
clean$explicit_f <- factor(exp_chr,
                           levels = c("False", "True", "Unknown"))

# mode
if (is.character(clean$mode)) {
  mode_num <- ifelse(tolower(clean$mode) == "major", 1L, 0L)
} else {
  mode_num <- as.integer(clean$mode)
}
clean$mode_f <- factor(mode_num, levels = c(0, 1),
                       labels = c("minor", "major"))

cat("mode_f levels:\n");     print(table(clean$mode_f))
cat("explicit_f levels:\n"); print(table(clean$explicit_f))

# --- 7. Keep modelling columns -----------------------------
keep_cols <- c("popularity", "valence", "danceability", "energy",
               "loudness", "acousticness", "instrumentalness",
               "speechiness", "tempo", "duration_min",
               "mode_f", "explicit_f")
clean <- clean[, keep_cols]

# --- 8. Sanity checks --------------------------------------
stopifnot(all(clean$popularity >= 0 & clean$popularity <= 100))
stopifnot(all(clean$valence    >= 0 & clean$valence    <= 1))

cat("Loudness > 0 dB:", sum(clean$loudness > 0), "\n")
cat("Tempo == 0 BPM:", sum(clean$tempo == 0), "\n")
cat("Popularity summary:\n"); print(summary(clean$popularity))

if (nlevels(clean$mode_f) < 2)
  stop("mode_f collapsed to one level.")
if (nlevels(clean$explicit_f) < 2)
  stop("explicit_f collapsed to one level.")

# --- 9. Save -----------------------------------------------
write.csv(clean, file.path(path_data, "spotify_clean_pop.csv"),
          row.names = FALSE)
cat("Saved data/spotify_clean_pop.csv\n")
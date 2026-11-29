# ============================================================
# 02_eda.R
# ============================================================

clean <- read.csv(file.path(path_data, "spotify_clean.csv"),
                  stringsAsFactors = TRUE)

num_vars <- c("valence", "danceability", "energy", "loudness",
              "acousticness", "instrumentalness", "speechiness",
              "tempo", "duration_min")

# --- Summary -------------------------------------------------
print(summary(clean[, num_vars]))

means <- sapply(clean[, num_vars], mean, na.rm = TRUE)
sds   <- sapply(clean[, num_vars], sd,   na.rm = TRUE)
eda_summary <- data.frame(variable = num_vars,
                          mean = as.numeric(means),
                          sd   = as.numeric(sds))
print(eda_summary)
write.csv(eda_summary, file.path(path_tables, "eda_summary.csv"),
          row.names = FALSE)

# --- Histograms (base reshape + ggplot) ----------------------
# Stack numeric vars into long format manually
hist_df <- data.frame(variable = rep(num_vars,
                                     each = nrow(clean)),
                      value    = unlist(clean[, num_vars],
                                        use.names = FALSE))
hist_df <- hist_df[!is.na(hist_df$value), ]

p_hist <- ggplot(hist_df, aes(x = value)) +
  geom_histogram(bins = 40, fill = "steelblue", color = "white") +
  facet_wrap(~ variable, scales = "free") +
  labs(title = "Distributions", x = NULL, y = "Count") +
  theme_minimal()
ggsave(file.path(path_figures, "histograms.png"), p_hist,
       width = 10, height = 7, dpi = 300)

# --- Categorical counts --------------------------------------
cat_df <- rbind(
  data.frame(variable = "mode_f",
             level = names(table(clean$mode_f)),
             count = as.integer(table(clean$mode_f))),
  data.frame(variable = "explicit_f",
             level = names(table(clean$explicit_f)),
             count = as.integer(table(clean$explicit_f)))
)
p_bar <- ggplot(cat_df, aes(x = level, y = count, fill = level)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ variable, scales = "free_x") +
  labs(title = "Categorical predictor counts", x = NULL, y = "Count") +
  theme_minimal()
ggsave(file.path(path_figures, "categorical_counts.png"), p_bar,
       width = 8, height = 4, dpi = 300)

# --- Scatterplots with loess --------------------------------
for (v in setdiff(num_vars, "valence")) {
  df <- data.frame(x = clean[[v]], y = clean$valence)
  df <- df[complete.cases(df), ]
  p <- ggplot(df, aes(x = x, y = y)) +
    geom_point(alpha = 0.05, size = 0.6) +
    geom_smooth(method = "loess", color = "red", se = FALSE) +
    labs(title = paste("Valence vs", v), x = v, y = "Valence") +
    theme_minimal()
  ggsave(file.path(path_figures, paste0("scatter_", v, ".png")),
         p, width = 6, height = 4, dpi = 300)
}

# --- Boxplots by categorical predictors ---------------------
p_box_mode <- ggplot(clean, aes(x = mode_f, y = valence, fill = mode_f)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "Valence by mode", x = NULL, y = "Valence") +
  theme_minimal()
ggsave(file.path(path_figures, "box_mode.png"), p_box_mode,
       width = 6, height = 4, dpi = 300)

p_box_exp <- ggplot(clean, aes(x = explicit_f, y = valence,
                               fill = explicit_f)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "Valence by explicit", x = NULL, y = "Valence") +
  theme_minimal()
ggsave(file.path(path_figures, "box_explicit.png"), p_box_exp,
       width = 6, height = 4, dpi = 300)

# --- Correlation matrix (GGally::ggcorr) --------------------
p_corr <- ggcorr(clean[, num_vars], label = TRUE,
                 label_size = 3, label_round = 2)
ggsave(file.path(path_figures, "corrplot.png"), p_corr,
       width = 9, height = 8, dpi = 300)

# --- GGpairs on 1,000-row sample ----------------------------
set.seed(603)
samp_idx <- sample(nrow(clean), 1000)
samp <- clean[samp_idx,
              c("valence", "danceability", "energy", "loudness",
                "acousticness", "tempo")]
p_pairs <- ggpairs(samp,
                   lower = list(continuous = wrap("smooth",
                                                  alpha = 0.3, size = 0.4)),
                   upper = list(continuous = wrap("cor", size = 3))) +
  labs(title = "GGpairs on 1,000-row sample")
ggsave(file.path(path_figures, "ggpairs_sample.png"), p_pairs,
       width = 10, height = 10, dpi = 300)
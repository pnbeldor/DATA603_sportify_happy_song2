# ============================================================
# 07_pop_eda.R
# Purpose: Vivid EDA for the popularity study.
# Output : output/figures/pop_*.png
# ============================================================

#source("00_setup_pop.R")
library(ggplot2); library(GGally)

clean <- read.csv(file.path(path_data, "spotify_clean_pop.csv"),
                  stringsAsFactors = TRUE)

num_vars <- c("popularity", "valence", "danceability", "energy",
              "loudness", "acousticness", "instrumentalness",
              "speechiness", "tempo", "duration_min")

# ---- 1. Summary table --------------------------------------
summ <- data.frame(
  variable = num_vars,
  mean = sapply(clean[, num_vars], mean, na.rm = TRUE),
  sd   = sapply(clean[, num_vars], sd,   na.rm = TRUE),
  min  = sapply(clean[, num_vars], min,  na.rm = TRUE),
  max  = sapply(clean[, num_vars], max,  na.rm = TRUE)
)
print(summ)
write.csv(summ, file.path(path_tables, "pop_eda_summary.csv"),
          row.names = FALSE)

# ---- 2. Histograms, one vivid colour per variable ----------
hist_df <- data.frame(
  variable = rep(num_vars, each = nrow(clean)),
  value    = unlist(clean[, num_vars], use.names = FALSE)
)
hist_df <- hist_df[!is.na(hist_df$value), ]
hist_df$variable <- factor(hist_df$variable, levels = num_vars)

p_hist <- ggplot(hist_df, aes(x = value, fill = variable)) +
  geom_histogram(bins = 40, colour = "white", alpha = 0.9,
                 linewidth = 0.2) +
  facet_wrap(~ variable, scales = "free") +
  scale_fill_manual(values = predictor_cols) +
  labs(title = "Distributions (popularity study)",
       subtitle = "Each predictor in its own vivid colour",
       x = NULL, y = "Count") +
  theme_vivid()
ggsave(file.path(path_figures, "pop_histograms.png"), p_hist,
       width = 11, height = 7.5, dpi = 300)

# ---- 3. Scatterplots: popularity vs each predictor ---------
for (v in setdiff(num_vars, "popularity")) {
  df <- data.frame(x = clean[[v]], y = clean$popularity)
  df <- df[complete.cases(df), ]
  col_v <- predictor_cols[[v]]
  
  p <- ggplot(df, aes(x = x, y = y)) +
    geom_point(alpha = 0.08, size = 0.7, colour = col_v) +
    geom_smooth(method = "loess", colour = vivid["indigo"],
                fill = vivid["gold"], se = TRUE, alpha = 0.25) +
    labs(title = paste("Popularity vs", v),
         subtitle = paste("Points in vivid", v, "colour; loess in indigo"),
         x = v, y = "Popularity") +
    theme_vivid()
  ggsave(file.path(path_figures, paste0("pop_scatter_", v, ".png")),
         p, width = 6.5, height = 4.2, dpi = 300)
}

# ---- 4. Boxplots: popularity by categoricals --------------
p_box_mode <- ggplot(clean, aes(x = mode_f, y = popularity, fill = mode_f)) +
  geom_boxplot(width = 0.5, colour = vivid["indigo"],
               alpha = 0.9, outlier.colour = vivid["grey"],
               outlier.size = 0.4) +
  scale_fill_manual(values = c("minor" = vivid["sky"],
                               "major" = vivid["teal"])) +
  labs(title = "Popularity by mode", x = NULL, y = "Popularity") +
  theme_vivid()
ggsave(file.path(path_figures, "pop_box_mode.png"), p_box_mode,
       width = 6, height = 4, dpi = 300)

p_box_exp <- ggplot(clean, aes(x = explicit_f, y = popularity,
                               fill = explicit_f)) +
  geom_boxplot(width = 0.5, colour = vivid["indigo"],
               alpha = 0.9, outlier.colour = vivid["grey"],
               outlier.size = 0.4) +
  scale_fill_manual(values = c("No" = vivid["grey"],
                               "Yes" = vivid["pink"],
                               "Unknown" = vivid["gold"])) +
  labs(title = "Popularity by explicit", x = NULL, y = "Popularity") +
  theme_vivid()
ggsave(file.path(path_figures, "pop_box_explicit.png"), p_box_exp,
       width = 6, height = 4, dpi = 300)

# ---- 5. Correlation matrix --------------------------------
p_corr <- ggcorr(clean[, num_vars],
                 label = TRUE, label_size = 3.2, label_round = 2,
                 low = vivid["pink"], mid = "white",
                 high = vivid["teal"]) +
  labs(title = "Correlation matrix (popularity study)",
       subtitle = "Pink = negative, teal = positive") +
  theme_vivid()
ggsave(file.path(path_figures, "pop_corrplot.png"), p_corr,
       width = 9, height = 8, dpi = 300)

# ---- 6. GGpairs, coloured by popularity quartile ----------
set.seed(603)
samp <- clean[sample(nrow(clean), 1000),
              c("popularity", "valence", "danceability", "energy",
                "loudness", "acousticness", "tempo")]
samp$pop_bin <- cut(samp$popularity,
                    breaks = quantile(samp$popularity, 0:4 / 4),
                    labels = c("Q1 least", "Q2", "Q3", "Q4 most"),
                    include.lowest = TRUE)

p_pairs <- ggpairs(
  samp, columns = 1:7, aes(colour = pop_bin, fill = pop_bin),
  lower = list(continuous = wrap("smooth", alpha = 0.3, size = 0.4)),
  upper = list(continuous = wrap("cor", size = 3)),
  diag  = list(continuous = wrap("densityDiag", alpha = 0.4))
) +
  scale_colour_manual(values = c(vivid["pink"], vivid["gold"],
                                 vivid["sky"], vivid["teal"])) +
  scale_fill_manual(values   = c(vivid["pink"], vivid["gold"],
                                 vivid["sky"], vivid["teal"])) +
  labs(title = "GGpairs: popularity quartiles in vivid colour",
       subtitle = "Q1 = least popular, Q4 = most popular") +
  theme_vivid()
ggsave(file.path(path_figures, "pop_ggpairs_sample.png"), p_pairs,
       width = 11, height = 11, dpi = 300)

cat("Vivid EDA figures written to", path_figures, "\n")
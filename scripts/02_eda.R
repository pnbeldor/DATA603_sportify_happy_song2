# ============================================================
# 02_eda.R
# ============================================================


# source palette (or paste the block from 00_setup.R here)
#source("00_setup.R")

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

# --- Histograms: each variable in its own colour ------------
hist_df <- data.frame(
  variable = rep(num_vars, each = nrow(clean)),
  value    = unlist(clean[, num_vars], use.names = FALSE)
)
hist_df <- hist_df[!is.na(hist_df$value), ]
hist_df$variable <- factor(hist_df$variable, levels = num_vars)

p_hist <- ggplot(hist_df, aes(x = value, fill = variable)) +
  geom_histogram(bins = 40, colour = "white", alpha = 0.85) +
  facet_wrap(~ variable, scales = "free") +
  scale_fill_manual(values = predictor_cols) +
  labs(title = "Distributions of valence and predictors",
       subtitle = "Each panel coloured by variable",
       x = NULL, y = "Count") +
  theme_web()
ggsave(file.path(path_figures, "histograms.png"), p_hist,
       width = 11, height = 7, dpi = 300)

# --- Categorical counts ------------------------------------
cat_df <- rbind(
  data.frame(variable = "mode_f",
             level = names(table(clean$mode_f)),
             count = as.integer(table(clean$mode_f))),
  data.frame(variable = "explicit_f",
             level = names(table(clean$explicit_f)),
             count = as.integer(table(clean$explicit_f)))
)

p_bar <- ggplot(cat_df, aes(x = level, y = count, fill = level)) +
  geom_col(width = 0.6, colour = "white") +
  facet_wrap(~ variable, scales = "free_x") +
  scale_fill_manual(values = c(
    "minor"   = web_pal["sky"],
    "major"   = web_pal["teal"],
    "No"      = web_pal["grey"],
    "Yes"     = web_pal["orange"],
    "Unknown" = web_pal["yellow"]
  )) +
  labs(title = "Categorical predictor counts",
       x = NULL, y = "Count") +
  theme_web()
ggsave(file.path(path_figures, "categorical_counts.png"), p_bar,
       width = 9, height = 4.5, dpi = 300)

# --- Scatterplots: valence vs each predictor ---------------
for (v in setdiff(num_vars, "valence")) {
  df <- data.frame(x = clean[[v]], y = clean$valence)
  df <- df[complete.cases(df), ]
  col_v <- predictor_cols[[v]]
  
  p <- ggplot(df, aes(x = x, y = y)) +
    geom_point(alpha = 0.06, size = 0.6, colour = col_v) +
    geom_smooth(method = "loess", colour = web_pal["orange"],
                fill = web_pal["yellow"], se = TRUE, alpha = 0.25) +
    labs(title = paste("Valence vs", v),
         subtitle = paste("Loess smoother in orange; points in", v, "colour"),
         x = v, y = "Valence") +
    theme_web()
  ggsave(file.path(path_figures, paste0("scatter_", v, ".png")),
         p, width = 6.5, height = 4.2, dpi = 300)
}

# --- Boxplots: valence by categorical predictors -----------
p_box_mode <- ggplot(clean, aes(x = mode_f, y = valence, fill = mode_f)) +
  geom_boxplot(width = 0.5, colour = web_pal["blue"], alpha = 0.85,
               outlier.colour = web_pal["grey"], outlier.size = 0.4) +
  scale_fill_manual(values = c("minor" = web_pal["sky"],
                               "major" = web_pal["teal"])) +
  labs(title = "Valence by mode", x = NULL, y = "Valence") +
  theme_web()
ggsave(file.path(path_figures, "box_mode.png"), p_box_mode,
       width = 6, height = 4, dpi = 300)

p_box_exp <- ggplot(clean, aes(x = explicit_f, y = valence,
                               fill = explicit_f)) +
  geom_boxplot(width = 0.5, colour = web_pal["blue"], alpha = 0.85,
               outlier.colour = web_pal["grey"], outlier.size = 0.4) +
  scale_fill_manual(values = c("No" = web_pal["grey"],
                               "Yes" = web_pal["orange"],
                               "Unknown" = web_pal["yellow"])) +
  labs(title = "Valence by explicit", x = NULL, y = "Valence") +
  theme_web()
ggsave(file.path(path_figures, "box_explicit.png"), p_box_exp,
       width = 6, height = 4, dpi = 300)

# --- Correlation matrix (GGally with colour gradient) ------
p_corr <- ggcorr(clean[, num_vars],
                 label = TRUE, label_size = 3, label_round = 2,
                 low = web_pal["orange"], mid = "white",
                 high = web_pal["teal"])
ggsave(file.path(path_figures, "corrplot.png"), p_corr,
       width = 9, height = 8, dpi = 300)

# --- GGpairs on 1,000-row sample, coloured by valence bin --
set.seed(603)
samp <- clean[sample(nrow(clean), 1000),
              c("valence", "danceability", "energy", "loudness",
                "acousticness", "tempo")]
samp$valence_bin <- cut(samp$valence,
                        breaks = quantile(samp$valence, 0:4 / 4),
                        labels = c("Q1 (sad)", "Q2", "Q3", "Q4 (happy)"),
                        include.lowest = TRUE)

p_pairs <- ggpairs(
  samp, columns = 1:6, aes(colour = valence_bin, fill = valence_bin),
  lower = list(continuous = wrap("smooth", alpha = 0.3, size = 0.4)),
  upper = list(continuous = wrap("cor", size = 3)),
  diag  = list(continuous = wrap("densityDiag", alpha = 0.4))
) +
  scale_colour_manual(values = c(web_pal["orange"], web_pal["yellow"],
                                 web_pal["sky"], web_pal["teal"])) +
  scale_fill_manual(values   = c(web_pal["orange"], web_pal["yellow"],
                                 web_pal["sky"], web_pal["teal"])) +
  labs(title = "GGpairs: valence quartiles coloured",
       subtitle = "Q1 = saddest, Q4 = happiest 1,000-track sample") +
  theme_web()
ggsave(file.path(path_figures, "ggpairs_sample.png"), p_pairs,
       width = 11, height = 11, dpi = 300)

# ============================================================
# 10_pop_interpretation.R
# Purpose: Final coefficient tables + vivid coefficient plot.
# Output : output/tables/pop_final_*.csv,
#          output/figures/pop_coef_plot.png
# ============================================================

#source("00_setup_pop.R")
library(ggplot2)

final_model <- readRDS(file.path(path_data, "pop_final_model.rds"))
clean       <- read.csv(file.path(path_data, "spotify_clean_pop.csv"),
                        stringsAsFactors = TRUE)

# ---- 1. Coefficients with 95% CI -------------------------
final_coefs <- as.data.frame(summary(final_model)$coefficients)
final_coefs$term <- rownames(final_coefs)
rownames(final_coefs) <- NULL
ci <- confint(final_model)
final_coefs$ci_low  <- ci[, 1]
final_coefs$ci_high <- ci[, 2]
print(final_coefs)
write.csv(final_coefs, file.path(path_tables, "pop_final_coefs.csv"),
          row.names = FALSE)

# ---- 2. Standardized coefficients ------------------------
num_cols <- c("popularity", "valence", "danceability", "energy",
              "loudness", "acousticness", "instrumentalness",
              "speechiness", "tempo", "duration_min")
clean_std <- clean
for (v in num_cols) clean_std[[v]] <- as.numeric(scale(clean[[v]]))

std_final <- update(final_model, data = clean_std)
std_tbl <- as.data.frame(summary(std_final)$coefficients)
std_tbl$term <- rownames(std_tbl)
std_tbl <- std_tbl[std_tbl$term != "(Intercept)", ]
std_tbl <- std_tbl[order(-abs(std_tbl$Estimate)), ]
print(std_tbl)
write.csv(std_tbl, file.path(path_tables, "pop_final_std_coefs.csv"),
          row.names = FALSE)

# ---- 3. Vivid coefficient plot ---------------------------
plot_df <- final_coefs[final_coefs$term != "(Intercept)", ]
plot_df$direction <- ifelse(plot_df$Estimate > 0, "Positive", "Negative")
plot_df$term <- factor(plot_df$term,
                       levels = plot_df$term[order(plot_df$Estimate)])

p_coefs <- ggplot(plot_df,
                  aes(x = Estimate, y = term, fill = direction)) +
  geom_col(width = 0.65, colour = "white", linewidth = 0.3) +
  geom_errorbarh(aes(xmin = ci_low, xmax = ci_high),
                 height = 0.2, colour = vivid["indigo"],
                 linewidth = 0.8) +
  geom_vline(xintercept = 0, colour = vivid["grey"],
             linetype = "dashed", linewidth = 0.7) +
  scale_fill_manual(values = c(Positive = vivid["teal"],
                               Negative = vivid["coral"])) +
  labs(title = "Final model coefficients (95% CI) — popularity",
       subtitle = "Teal = positive effect, coral = negative effect",
       x = "Estimated effect on popularity", y = NULL) +
  theme_vivid() +
  theme(legend.position = "bottom",
        legend.title = element_blank())
ggsave(file.path(path_figures, "pop_coef_plot.png"), p_coefs,
       width = 8.5, height = 6, dpi = 300)

cat("Vivid coefficient plot written to",
    file.path(path_figures, "pop_coef_plot.png"), "\n")

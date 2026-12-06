
# library(tydiverse)
library(knitr)
library(broom)
library(car)
library(MASS)
library(leaps)
#library(coorplot)
library(GGally)
library(lmtest)
library(sandwich)
library(olsrr)
library(ggplot2)


df <-read.csv("data/sportify_tracks_dataset.csv")
head(df)

summary(df)
names(df)

str(df)
nrow(df)
unique(df)


# Recode variables
df$duration_min <- df$duration_ms / 60000
df$mode_f <- factor(df$mode, levels = c(0, 1), labels = c("minor", "major"))
df$explicit_f <- factor(df$explicit, levels = c("False", "True"), labels = c("No", "Yes"))

# Drop unused columns
df <- subset(df, select = -c(track_name, artists, album_name, popularity, key, liveness, time_signature))

write.csv(df, "data/sportify_clean.csv")



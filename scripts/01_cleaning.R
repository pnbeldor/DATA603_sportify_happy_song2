
# library(tydiverse)
library(knitr)
library(broom)
#library(car)
library(MASS)
#library(leaps)
#library(coorplot)
library(GGally)
#library(lmtest)
library(sandwich)
#library(olsrr)
library(ggplot2)


df <-read.csv("data/sportify_tracks_dataset.csv")
head(df)

summary(df)
names(df)

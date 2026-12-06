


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

clean_df <- read.csv("data/sportify_clean.csv")
head(clean_df)

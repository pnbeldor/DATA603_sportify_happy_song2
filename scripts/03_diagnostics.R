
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


full_model<- lm(valence ~(danceability + energy + loudness + explicit_f + mode_f), data = clean_df)

summary(full_model)


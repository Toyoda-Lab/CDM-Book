###
###Introduction to cognitive diagnostic models
###

################Chapter20
library(GDINA)
dat <- read.csv("dat/Chapter20_data.csv");head(dat)

#{Category-level Q-matrix: Table20.3
Q <- read.csv("dat/Chapter20_Q.csv");Q

#sequential G-DINA mode
mod <- GDINA(dat, Q, sequential = TRUE)

# Parameter estimation results: Table20.4
coef(mod, what = "delta",digits = 3 )


# MAP estimates of attribute profiles: Table20.5
head(personparm(mod,what = "MAP"))


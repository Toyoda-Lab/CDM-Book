###
###Introduction to cognitive diagnostic models
###

################Chapter6
library(GDINA)
set.seed(1234)

dat <- read.csv("dat/Chapter06_data.csv",header=TRUE);head(dat)
Q <- read.csv("dat/Chapter06_Q.csv",header=TRUE);Q

models <- c(rep("DINO", 2),
            rep("DINA", 2),
            rep("ACDM", 2),
            rep("RRUM", 2))

# Estimate using specified models
mod1 <- GDINA(dat = dat, Q = Q, model = models, control = list(nstarts = 200)); summary(mod1)


# Parameter estimation results: Table 6.1
coef(mod1, what = "gs", digits = 3)
coef(mod1, what = "delta", digits = 3)
coef(mod1, what = "rrum", digits = 3)

# item success probabilities of each attribute pattern: Table 6.2
coef(mod1, what = "LCpro",digits = 3)

#MLE estimates of attribute profiles: Table 6.3
head(personparm(mod1, what = "MLE"))

# model selection: Table 6.4
mod2 <- GDINA(dat, Q = Q, model = "DINA", control = list(nstarts = 200));summary(mod2)
mod3 <- GDINA(dat, Q = Q, model = "DINO", control = list(nstarts = 200));summary(mod3)
anova(mod1, mod2, mod3)



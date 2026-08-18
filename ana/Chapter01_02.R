###
###Introduction to cognitive diagnostic models
###

install.packages("GDINA")

###############Chapter 1,2
library(GDINA)
fraction_01 <- read.csv("dat/fraction_01.csv",header=T)
Qf_01       <- read.csv("dat/Q_fraction_01.csv",header=T)

#DINA
mod1        <- GDINA(dat = fraction_01, Q = Qf_01, model = "DINA")

# EAP estimates of attribute profiles
personparm(mod1) 

# guessing and slip parameters 
coef(mod1, what = "gs",digits = 3) 

# item success probabilities of each attribute pattern.
coef(mod1, what = "LCprob", digits = 3) 

# joint attribute distribution. The total is 1.0.
coef(mod1, what = "lambda", digits = 3) 

# marginal mastery probabilities
personparm(mod1, what='mp', digits=3) 


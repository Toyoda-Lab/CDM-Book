###
###Introduction to cognitive diagnostic models
###

###############Chapter 5
library(GDINA)
fraction_01  <- read.csv("dat/fraction_01.csv",header=T)
Qf_01        <- read.csv("dat/Q_fraction_01.csv",header=T)

# logit link = LLM
mod_logit    <- GDINA(dat = fraction_01, Q = Qf_01, model = "LLM")

# log link = RRUM
mod_log      <- GDINA(dat = fraction_01, Q = Qf_01, model = "RRUM") 

# identity link = ACDM
mod_identity <- GDINA(dat = fraction_01, Q = Qf_01, model = "ACDM") 

# lambda's parameter 
coef(mod_logit,    what = "delta")
coef(mod_log,      what = "delta")
coef(mod_identity, what = "delta")

# item success probabilities of each attribute pattern
coef(mod_logit,    what = "LCprob", digits = 3) 
coef(mod_log,      what = "LCprob", digits = 3) 
coef(mod_identity, what = "LCprob", digits = 3)

# model selection
anova(mod_logit,mod_log,mod_identity)



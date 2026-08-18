###
###Introduction to cognitive diagnostic models
###

################Chapter21
library(GDINA)
dat <- read.csv("dat/Chapter21_data.csv",header = TRUE)
Q <- read.csv("dat/Chapter21_Q.csv",header = TRUE)

#Generalized Multiple-Strategy Cognitive Diagnosis Model
est <-GMSCDM(dat, msQ=Q,model = "DINA")

# Parameter estimation results: Table21.2
est2$delta

#Strategy selection probabilities: Table21.3
est$sprv

#MLE estimates of attribute profiles: Table21.4
att <-est$att;head(att$MLE)

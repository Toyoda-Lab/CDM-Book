###
###Introduction to cognitive diagnostic models
###

################Chapter 8
library(GDINA)
set.seed(1234)
dat <- read.csv("dat/fouroperation_01.csv",header=T)
Q       <- read.csv("dat/Q_fouroperation_01.csv",header=T)

#Generalized DINA model
mod1        <- GDINA(dat, Q,model = "GDINA")

# Parameter estimation results: Table8.1
coef(mod1, what = "delta", withSE = "TRUE", digits = 3)

#Estimation results with fixed and free parameters: Table8.3, 8.4
dat2 <- read.csv("dat/chapter08_data_B.csv",header=T)
head(dat2)

initials <- coef(mod1, what = "itemprob")
prior <- coef(mod1, what = "lambda") 

mod2 <-GDINA(dat = dat2, Q = Q, 
             catprob.parm = initials,
             att.prior = prior,att.dist = "fixed", 
             control = list(maxitr = 0))

mod3        <- GDINA(dat2, Q,model = "GDINA")
coef(mod2, what = "delta",withSE = "TRUE", digits = 3)
coef(mod3, what = "delta",withSE = "TRUE", digits = 3 )

head(personparm(mod2, what = "mp", digits = 3))
head(personparm(mod3, what = "mp", digits = 3))

#Parameter estimation results for a test containing both fixed and free parameters: Table8.5
dat3 <- read.csv("dat/Chapter08_data_C.csv",header = T)
Q1 <- matrix(c(0, 0, 1, 1, 0,
               0, 0, 0, 1, 1),ncol = 5, byrow = TRUE);colnames(Q1) <- c("a1", "a2", "a3", "a4", "a5")
Q2 <- rbind(Q, Q1)

initials_12 <- initials

for (j in 11:12) {
  req_att <- sum(Q2[j, ] > 0)
  req_par <- 2^req_att
  initials_12[[j]] <- seq(0.2, 0.8, length.out = req_par)
}

mod4 <- GDINA(dat3, Q2, 
              catprob.parm = initials_12,
              att.prior = prior,
              att.dist = "fixed",
              control = list(maxitr = c(rep(0, 10), rep(2000, 2))))


coef(mod4, what = "delta",withSE = TRUE,digit = 3)

#Estimation results for a test containing both fixed and free parameters: Table8.6
head(personparm(mod4, what = "mp", digits = 3))
head(personparm(mod4, digits = 3))
coef(mod4, what = "delta",withSE = "TRUE", digits = 3)

#Attribute correlations: Table8.7
library(psych)
patt <- extract(mod1, "attributepattern")
weights <- extract(mod1, "att.prior")
poly_cor <- psych::polychoric(x = patt, weight = weights)$rho


print(round(poly_cor, 3))

###############Chapter 24

# FC-DCM
library(GDINA)
library(cdmTools)
Q   <- read.csv("dat/Q_work.csv")
dat <- read.csv("dat/work.csv")
polarity <- read.csv("dat/work_polarity.csv")
fit <- FCGDINA(dat = dat, Q = Q, polarity = polarity)

# Parameter estimation results: Table 24.2
coef(fit$GDINA.obj, "delta", digits=3)

# Success probabilities for each mastery pattern
coef(fit$GDINA.obj, digits=3)

# Attribute mastery pattern matrix
personparm(fit$GDINA.obj)

# FC-MIRT
library(cmdstanr)
library(posterior)

X01 <- read.csv("dat/chapter24_fcmirt_data.csv",header=T)
X01 <- as.matrix(X01)

# Specification of Tminus and Tplus
Tminus<-c( 01,01,01,02,02,03)
Tplus <-c( 02,03,04,03,04,04)

# Stan data list for estimating a and b
data_A<-list(n=nrow(X01),m=6,t=4,K=Tplus,L=Tminus,x=X01)
par<-c("b","Sodes","theta")

# Compile the Stan model and estimate a and b
model_A <- cmdstan_model("stan/Chapter24_FCMIRT.stan")
fit_A <- model_A$sample(data = data_A, chains=4,iter_sampling=500,
                        iter_warmup=200,parallel_chains=4,seed=1234) 

fit_A$summary(variables = c("b"))
fit_A$summary(variables = c("Sodes"))
fit_A$summary(variables = c("theta"))[1:4,]
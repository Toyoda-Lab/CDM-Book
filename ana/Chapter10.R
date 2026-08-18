###
###Introduction to cognitive diagnostic models
###

###############Chapter 10
# If cdmTools is not installed, run:
# install.packages("cdmTools")
library(GDINA)
library(CDM)
library(cdmTools)

# Various goodness-of-fit indices for the 7-item fractions test
# Loading the data
fraction_01 <- as.matrix(read.csv("dat/fraction_01.csv",header=T))
Qf_01       <- as.matrix(read.csv("dat/Q_fraction_01.csv",header=T))

# package GDINA
mod1 <- GDINA(fraction_01, Qf_01, model = "DINA")

modelfit(mod1) # M_2, RMSEA_2, SRMSR
round(CA(mod1)$CCM,3) # CCM
round(CA(mod1)$tau_l,3) # tau_l
round(CA(mod1)$tau,3) # tau
round(CA(mod1)$tau_k,3) # tau_k

# package CDM
mod2 <- gdina(fraction_01, Qf_01, rule="DINA" )

round(mod2$itemfit.rmsea,3) # RMSEA_j
round(mod2$mean.rmsea,3) # RMSEA_j (mean)

# package cdmtools
fraction_02<-rbind(c(0,0,0,1,1,1,1),fraction_01);head(fraction_02)
fraction_fit <- GDINA(fraction_02, Qf_01, model = "DINA")

frac_person_Fit <- personFit(fraction_fit)
head(frac_person_Fit$stat,n=2) # statistics
head(frac_person_Fit$adjp,n=2) # adjusted p-values

# Tatsuoka
dat <- realdata_Tatsuoka1990$dat
Q   <- realdata_Tatsuoka1990$Q

mod_T  <- GDINA(dat, Q, model = "DINA")
mod_T2 <- gdina(dat, Q, rule="DINA" )

modelfit(mod_T)
round(mod_T2$mean.rmsea,3)
round(CA(mod_T)$tau,3)
round(mean(CA(mod_T)$tau_k),3)

# ECPE
dat <- realdata_ECPE$dat
Q   <- realdata_ECPE$Q

mod_E  <- GDINA(dat, Q, model = "DINA")
mod_E2 <- gdina(dat, Q, rule="DINA" )

modelfit(mod_E)
round(mod_E2$mean.rmsea,3)
round(CA(mod_E)$tau,3)
round(mean(CA(mod_E)$tau_k),3)

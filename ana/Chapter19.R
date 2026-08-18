###
###Introduction to cognitive diagnostic models
###

###############Chapter 19
library(GDINA)
dat  <- read.csv("dat/quadraticfunction_01.csv",header=T)
Q_po <- read.csv("dat/Q_quadraticfunction_po.csv",header=T)
Q_01 <- read.csv("dat/Q_quadraticfunction_10.csv",header=T)

# polytomous attribute model
mod_po <- GDINA(dat, Q_po, model = "DINA")

# dichotomous attribute model
mod_01 <- GDINA(dat, Q_01, model = "DINA")

# latent profiles
prof_po <- personparm(mod_po)
prof_01 <- personparm(mod_01)
head(prof_po,8)
head(prof_01,8)

# Subset polytomous levels by binary mastery status
## Frequency distribution of poly-levels for Attribute 1
a1_po_masters    <- prof_po[prof_01[,1] == 1, ] 
a1_po_nonmasters <- prof_po[prof_01[,1] == 0, ]
table(a1_po_masters[, 1])
table(a1_po_nonmasters[, 1])

## Frequency distribution of poly-levels for Attribute 2
a2_po_masters    <- prof_po[prof_01[,2] == 1, ] 
a2_po_nonmasters <- prof_po[prof_01[,2] == 0, ]
table(a2_po_masters[, 2])
table(a2_po_nonmasters[, 2])

# model selection
anova(mod_po, mod_01)

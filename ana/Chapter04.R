###
############### Chapter04_DINO
###

# If GDINA is not installed, run:
# install.packages("GDINA")
library(GDINA)

set.seed(123)

##### fraction test
fraction          <- read.csv("dat/fraction_01.csv",header=T)
fraction_Qf       <- read.csv("dat/Q_fraction_01.csv",header=T)

# DINO
mod1_DINO   <- GDINA(dat = fraction, Q = fraction_Qf, model = "DINO")

# EAP estimates of attribute profiles
personparm(mod1_DINO) 

# guessing and slip parameters 
coef(mod1_DINO, what = "gs",digits = 3) 

# item success probabilities of each attribute pattern.
coef(mod1_DINO, what = "LCprob", digits = 3) 

# DINA
mod1_DINA   <- GDINA(dat = fraction, Q = fraction_Qf, model = "DINA")

# RRUM
mod1_RRUM   <- GDINA(dat = fraction, Q = fraction_Qf, model = "RRUM")

# model selection
anova(mod1_DINA, mod1_RRUM, mod1_DINO)


##### NIKKEI test
NIKKEI          <- read.csv("dat/NIKKEI_03.csv",header=T)
NIKKEI_Qf       <- read.csv("dat/Q_NIKKEI_03.csv",header=T)

# DINO
set.seed(123)
mod2_DINO   <- GDINA(dat = NIKKEI, Q = NIKKEI_Qf, model = "DINO")

# EAP estimates of attribute profiles
personparm(mod2_DINO)

# guessing and slip parameters 
coef(mod2_DINO, what = "gs",digits = 3) 

# item success probabilities of each attribute pattern.
coef(mod2_DINO, what = "LCprob", digits = 3) 

# DINA
mod2_DINA   <- GDINA(dat = NIKKEI, Q = NIKKEI_Qf, model = "DINA")

# RRUM
mod2_RRUM   <- GDINA(dat = NIKKEI, Q = NIKKEI_Qf, model = "RRUM")

# model selection
anova(mod2_DINA, mod2_RRUM, mod2_DINO)

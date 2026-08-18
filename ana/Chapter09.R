###
############### Chapter09_subM
###

library(GDINA)

fraction_01 <- read.csv("dat/fraction_01.csv", header = TRUE)
Qf_01       <- read.csv("dat/Q_fraction_01.csv", header = TRUE)

dat <- as.matrix(fraction_01)
Q   <- as.matrix(Qf_01)

J <- nrow(Q)                 # Number of items
Kj <- rowSums(Q)             # Number of attributes required by each item (= K_j)

# ------------------------------------------------------------
# 0) Reference: DINA
# ------------------------------------------------------------
mod_dina <- GDINA(dat = dat, Q = Q, model = "DINA")

personparm(mod_dina)
coef(mod_dina, what = "gs", digits = 3)
coef(mod_dina, what = "LCprob", digits = 3)
coef(mod_dina, what = "lambda", digits = 3)

# ------------------------------------------------------------
# 1) Estimate DINA by explicitly specifying the design matrix (UDF)
# ------------------------------------------------------------
# Generate the design matrix for each item
D_dina <- lapply(Kj, designmatrix, model = "DINA")  

mod_dina_dm <- GDINA(
  dat = dat, Q = Q,
  model = rep("UDF", J),
  design.matrix = D_dina,
  linkfunc = "logit"
)

# Output (Table 9.1)
personparm(mod_dina_dm)
coef(mod_dina_dm, what = "delta", digits = 3)
coef(mod_dina_dm, what = "LCprob", digits = 3)
coef(mod_dina_dm, what = "lambda", digits = 3)


# ------------------------------------------------------------
# 2) DINO: both built-in and design.matrix (UDF) specifications
# ------------------------------------------------------------
# Explicitly specify DINO using design.matrix (UDF) 
# Generate the design matrix for each item
D_dino <- lapply(Kj, designmatrix, model = "DINO")

mod_dino_dm <- GDINA(
  dat = dat, Q = Q,
  model = rep("UDF", J),
  design.matrix = D_dino,
  linkfunc = "identity"
)

# Output (Table 9.2)
personparm(mod_dino_dm)
coef(mod_dino_dm, what = "delta", digits = 4)
coef(mod_dino_dm, what = "LCprob", digits = 3)
coef(mod_dino_dm, what = "lambda", digits = 3)


# ------------------------------------------------------------
# 3) Express R-RUM using design.matrix + log link 
# (= equivalent to log-ACDM)
# ------------------------------------------------------------
# 3-1) Built-in RRUM (for comparison)
rrum_fit <- GDINA(dat = dat, Q = Q, model = "RRUM")

# Output (Table 9.4)
personparm(rrum_fit)
coef(rrum_fit, what="rrum", withSE=TRUE, SE.type=2)
coef(rrum_fit, what="delta", withSE=TRUE, SE.type=2)


coef(mod_rrum_dm, what = "delta", digits = 3)
coef(mod_rrum_dm, what = "LCprob", digits = 3)
coef(mod_rrum_dm, what = "lambda", digits = 3)


# 3-2) Construct RRUM using design.matrix (UDF): 
# D is the ACDM design matrix 
# Generate the design matrix for each item
D_acdm <- lapply(Kj, designmatrix, model = "ACDM")

mod_rrum_dm <- GDINA(
  dat = dat, Q = Q,
  model = rep("UDF", J),
  design.matrix = D_acdm,
  linkfunc = "log",
  control = list(conv.type = "neg2LL"),
  solver = "slsqp"
)

personparm(mod_rrum_dm)

# Output (Table 9.3)
coef(mod_rrum_dm, what = "delta", digits = 3)
coef(mod_rrum_dm, what = "LCprob", digits = 3)
coef(mod_rrum_dm, what = "lambda", digits = 3)

# Output 
#item1
gamma1 <- round(exp(-3.346),4)
pai1 <- exp(-3.414)/gamma1
#item2
gamma2 <- round(exp(-3.155),4)
pai2 <- exp(-3.184)/gamma2

#item4
gamma41 <- round(exp(-3.923),4)
gamma42 <- round(exp(-2.765),4)
pai4 <- exp(-6.787)/(gamma41*gamma42)

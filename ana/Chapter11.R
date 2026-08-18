###
############### Chapter11_nonparametric
###

library(cdmTools)

set.seed(123)
options(stringsAsFactors = FALSE)

# R-DINA
# =========================================================
# 1) 7-item fraction test (first 30 examinees)
# =========================================================
fraction_01 <- read.csv("dat/fraction_01.csv",header=T)
Qf_01       <- read.csv("dat/Q_fraction_01.csv",header=T)
fraction_01_top30 <- as.matrix(fraction_01[1:30, , drop = FALSE])

frac_Rdina <- cdmTools::RDINA(
  dat = fraction_01_top30,
  Q = Qf_01,
  gate = "AND",
  est = "Brent",
  tau.alpha = "MAP",
  verbose = FALSE,
  seed = 123
)

frac_Rdina$phi

#table 11.1
frac_Rdina$EAP

frac_Rdina$MAP
frac_Rdina$MLE

#table 11.3,11.4,11.5
frac_Rdina$post.probs

frac_Rdina$test.fit

#table 11.6
frac_Rdina$class.accu


# =========================================================
# 2) 4-item equation test (first 30 examinees)
# =========================================================

dat <- read.csv("dat/equation_01.csv", header = TRUE)
Q <- read.csv("dat/Q_equation_01.csv", header = TRUE)

eq_dat30 <- dat[1:30, , drop = FALSE]
rownames(Q) <- colnames(eq_dat30)

eq_RDINO <- RDINA(
  dat = eq_dat30,
  Q = Q,
  gate = "OR",
  est = "Brent",
  tau.alpha = "MAP",
  verbose = FALSE,
  seed = 123
)

eq_RDINO$phi

#table 11.8
eq_RDINO$EAP
eq_RDINO$MAP
eq_RDINO$MLE

eq_RDINO$post.probs
eq_RDINO$test.fit

#table 11.10
eq_RDINO$class.accu


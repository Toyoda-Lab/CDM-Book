###### Chapter 14

library(GDINA)
library(cdmTools)


#######################################
#Numerical identification of Tatsuoka1990

set.seed(1234);                        #Guarantee of reproducibility of results
seeds <- round(runif(15)*1000,0);      #Perform the calculation 15 times

data(realdata_Tatsuoka1990)

dat <- realdata_Tatsuoka1990$dat
Q   <- realdata_Tatsuoka1990$Q

#Solution for each seed
fit_once <- function(seed, nstarts = 20) {
  mod <- GDINA(
    dat,
    Q,
    model = "DINA",
    att.dist = "saturated",
    control = list(
      nstarts = nstarts,
      randomseed = seed,
      maxitr = 2000,
      conv.crit = 1e-4
    ),
    verbose = 0
  )

  gs <- coef(mod, what = "gs")
  p  <- extract(mod, "att.prior")

  list(
    seed   = seed,
    logLik = as.numeric(logLik(mod)),
    guess  = gs[, "guessing"],
    slip   = gs[, "slip"],
    p      = as.numeric(p)
  )
}

res <- lapply(seeds, fit_once, nstarts = 30)

G <- do.call(cbind, lapply(res, `[[`, "guess"))
S <- do.call(cbind, lapply(res, `[[`, "slip"))
P <- do.call(cbind, lapply(res, `[[`, "p"))

#The difference between the maximum and minimum values
guess_range <- apply(G, 1, function(x) max(x) - min(x))
slip_range  <- apply(S, 1, function(x) max(x) - min(x))
p_range     <- apply(P, 1, function(x) max(x) - min(x))

guess_range
slip_range
sort(p_range, decreasing = TRUE)[1:20]


#######################################
##Exploratory Discrete Factor Loading Method for Q-Matrix Specification

fraction_01 <- read.csv("dat/fraction_01.csv",header=T)
Qf_01       <- read.csv("dat/Q_fraction_01.csv",header=T)
Qf_01
sugQ1 <- estQ(r = fraction_01, K = 3);            # Estimate Q-matrix
sugQ1
sugQ1$est.Q <- orderQ(sugQ1$est.Q, Qf_01)$order.Q;# Reorder Q-matrix attributes
sugQ1$est.Q
mean(sugQ1$est.Q == Qf_01);     # Check similarity with the generating Q-matrix

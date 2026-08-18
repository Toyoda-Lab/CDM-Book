###
###Introduction to cognitive diagnostic models
###

###############Chapter 3
# If rrum is not installed, run:
# install.packages("rrum")
library(rrum)

dat <- as.matrix(read.csv("dat/NIKKEI_03.csv"))
Q   <- as.matrix(read.csv("dat/Q_NIKKEI_03.csv"))

# RRUM via Gibbs sampling
set.seed(123)
Gibbs.out = rrum(dat, Q, chain_length = 25000)

# Burn-in iterations
burnin = 1:5000

# item parameters (mean/post.sd) (Table 3.1)
(pistar.mean = round(with(Gibbs.out, apply(PISTAR[,-burnin], 1, mean)), 3))
(pistar.sd = round(with(Gibbs.out, apply(PISTAR[,-burnin], 1, sd)), 3))
(rstar.mean = round(with(Gibbs.out, apply(RSTAR[,,-burnin], c(1, 2), mean)), 3))
(rstar.sd = round(with(Gibbs.out, apply(RSTAR[,,-burnin], c(1, 2), sd)), 3))

# EAP estimates of attribute profiles 
alpha_EAP <- apply(Gibbs.out$ALPHA[, , -burnin, drop=FALSE], c(1,2), mean)
# Classify mastery at 0.5 (Equation 3.6)
(alpha_est <- ifelse(alpha_EAP >= 0.5, 1L, 0L))

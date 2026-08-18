###############Chapter 22

### Multiple-Group DINA model
### Model without DIF vs Model with DIF

library(GDINA)

# Q-matrix
Q <- sim10GDINA$simQ
J <- nrow(Q)
K <- ncol(Q)

# Parameter settings
N1 <- 3000
N2 <- 3000

# Group 1
gs1 <- matrix(rep(0.10, 2 * J), ncol = 2)
colnames(gs1) <- c("guess", "slip")

# Group 2
gs2 <- matrix(rep(0.20, 2 * J), ncol = 2)
colnames(gs2) <- c("guess", "slip")

# Data generation
sim1 <- simGDINA(
  N = N1,
  Q = Q,
  gs.parm = gs1,
  model = "DINA",
  att.dist = "higher.order",
  higher.order.parm = list(
    theta = rnorm(N1),
    lambda = data.frame(
      a = rep(1.5, K),
      b = seq(-1, 1, length.out = K)
    )
  )
)

sim2 <- simGDINA(
  N = N2,
  Q = Q,
  gs.parm = gs2,
  model = "DINA",
  att.dist = "higher.order",
  higher.order.parm = list(
    theta = rnorm(N2),
    lambda = data.frame(
      a = rep(1.5, K),
      b = seq(-1, 1, length.out = K)
    )
  )
)

# Combine data
dat <- rbind(extract(sim1, "dat"), extract(sim2, "dat"))
gr  <- rep(c(1, 2), c(N1, N2))

## Model without DIF
# Assume item parameters are equal across groups
fit_nodif <- GDINA(
  dat = dat,
  Q = Q,
  group = gr,
  model = "DINA"
)

# Model with DIF
dat_dif <- bdiagMatrix(
  list(extract(sim1, "dat"), extract(sim2, "dat")),
  fill = NA
)

Q_dif <- rbind(Q, Q)

fit_dif <- GDINA(
  dat = dat_dif,
  Q = Q_dif,
  group = gr,
  model = "DINA"
)

# Comparison of information criteria
summary(fit_nodif)
summary(fit_dif)

# estimated parameters
coef(fit_nodif, what = "gs")
coef(fit_dif, what = "gs")


### testlet

### If cmdstanr is not installed, run:
# install.packages("cmdstanr")
library(cmdstanr)

dat <- as.matrix(read.csv("dat/Testlet_22.csv"))
Q   <- as.matrix(read.csv("dat/Q_Testlet_22.csv"))

I <- nrow(dat); J <- ncol(dat); K <- ncol(Q)
d <- c(1,1,1,2,2,2,2,3)
M_obs <- max(d)

A <- as.matrix(expand.grid(replicate(K, 0:1, simplify = FALSE)))
A <- unname(A[, K:1, drop = FALSE])
C <- nrow(A)

has_gamma <- as.integer(tabulate(d, nbins = M_obs) > 1)
gamma_id <- integer(M_obs)
gamma_id[has_gamma == 1] <- seq_len(sum(has_gamma))
M_gamma <- sum(has_gamma)

data <- list(I = I, J = J, K = K, C = C, M_obs = M_obs, 
                  M_gamma = M_gamma, X = dat, Q = Q, A = A, d = as.integer(d),
                  has_gamma = as.integer(has_gamma), 
                  gamma_id = as.integer(gamma_id)
                  )

# MCMC
mod <- cmdstan_model("stan/Chapter22_Testlet.stan")
fit <- mod$sample(data = data, chains = 4, parallel_chains = 4, 
                  iter_warmup = 1000, iter_sampling = 1000, seed = 1234,
                  refresh = 100
                  )

# Table 22.3
sigma_gamma_sum <- fit$summary(variables = "sigma_gamma","mean", "sd",
  ~posterior::quantile2(., probs = c(.025, .05, .5, .95, .975))
)[, c("variable", "mean", "sd", "q2.5", "q5", "q50", "q95", "q97.5")]
sigma_gamma_sum[, -1] <- lapply(sigma_gamma_sum[, -1],\(x) sprintf("%.3f", x))
sigma_gamma_sum

# Table 22.4
g <- fit$summary(variables = "gamma","mean", "sd", 
                 ~posterior::quantile2(., probs = c(.025, .05, .5, .95, .975))
)[, c("variable", "mean", "sd", "q2.5", "q5", "q50", "q95",
      "q97.5")]
for (tt in 1:2) {
  x <- g[grepl(paste0(",", tt, "\\]"), g$variable),
         c("variable", "mean", "sd", "q2.5", "q5", "q50", "q95", "q97.5")]
  for (y in list(x[order(x$mean), ][1, , drop = FALSE],
                 x[order(-x$mean), ][1, , drop = FALSE])) {
    y[, -1] <- lapply(y[, -1], \(z) sprintf("%.3f", z))
    print(y)
  }
}

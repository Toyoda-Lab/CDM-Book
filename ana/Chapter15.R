###### Chapter 10
# If cmdstanr, posterior, bayesplot and ggplot2 are not installed, run:
# install.packages("cmdstanr")
# install.packages("posterior")
# install.packages("bayesplot")
# install.packages("ggplot2")
library(cmdstanr)
library(posterior)
library(bayesplot)
library(ggplot2)

dat   <- as.matrix(read.csv("dat/equation_01.csv", header = T))
Q     <- as.matrix(read.csv("dat/Q_equation_01.csv", header = T))
K     <- ncol(Q)
J     <- nrow(Q)
alpha <- as.matrix(expand.grid(rep(list(0:1), K)))
C     <- nrow(alpha)

# Prepare the data list for Stan 
data <- list(I = nrow(dat), J = ncol(dat), K = K, C = C,
             x = dat, Q = Q, alpha = alpha)

### NIDO
# Compile the Stan model and run MCMC sampling
model <- cmdstan_model("stan/Chapter15_NIDO.stan")
fit <- model$sample(data = data, seed = 1234, parallel_chains = 4)

# summary
print(fit$summary(variables = c("Vc", "tau", "beta")))

# tau/beta parameters and joint attribute distribution
cols <- c("variable","mean","sd","q2.5","q5","q50","q95","q97.5")
param <- fit$summary(c("tau","beta","Vc"), "mean","sd",
                     ~posterior::quantile2(., probs=c(.025,.05,.5,.95,.975)))[, cols]
param[,-1] <- lapply(param[,-1], \(x) sprintf("%.3f", round(x, 3)))
param

# histgram of tau[1] parameters
color_scheme_set("gray")
p <- mcmc_hist(fit$draws("tau[1]")) +
  geom_vline(xintercept = -1.665, linetype = "dashed", linewidth = 1) +
  geom_vline(xintercept =  0.253, linetype = "dashed", linewidth = 1) +
  theme(
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    plot.title   = element_blank(),
    text = element_text(size = 25),
    axis.text = element_text(size = 25),
    axis.text.y  = element_text(size = 25),
    axis.ticks.y = element_line()
  )
print(p)

# MAP estimates of tau/beta parameters
fit_map <- model$optimize(data = data, seed = 1234)
fit_map$summary(variables = c("tau", "beta"))

# Estimated item success probabilities for each attribute pattern
draws <- fit$draws(c("tau", "beta"))
summ  <- posterior::summarise_draws(draws, mean)
tau_mean  <- summ$mean[grep("^tau\\[",  summ$variable)]
beta_mean <- summ$mean[grep("^beta\\[", summ$variable)]
P_mean <- matrix(NA, nrow = J, ncol = C)

for (j in 1:J) {
  for (c in 1:C) {
    eta_jc <- sum((tau_mean + beta_mean * alpha[c, ]) * Q[j, ])
    P_mean[j, c] <- plogis(eta_jc)
  }
}

colnames(P_mean) <- apply(alpha, 1, paste0, collapse = "")
rownames(P_mean) <- paste0("Item", 1:J)
round(P_mean, 3)

# traceplot of tau[1]/beta[1] parameters
draws <- fit$draws(inc_warmup = F)
p <- mcmc_trace(draws, pars = c("tau[1]", "beta[1]")) +
  facet_wrap(~parameter, ncol = 1, scales = "free_y") +
  theme(
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    strip.text   = element_blank(),
    axis.text.x  = element_text(size = 15)
  ) +
  scale_x_continuous(
    labels = function(x) {
      labs <- as.character(x)
      labs[1] <- expression(italic(B))
      labs
    }
  )
print(p)

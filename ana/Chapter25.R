###############Chapter 25
library(cdcatR)
library(GDINA)
library(cdmTools)
library(ggplot2)
library(dplyr)

source("dat/Chapter25_func.R")

Q <- as.matrix(read.csv("dat/Chapter25_Q.csv"))
att.v <- as.matrix(read.csv("dat/Chapter25_att.csv"))
dat.v <- as.matrix(read.csv("dat/Chapter25_dat_validation.csv"))
dat.large <- as.matrix(read.csv("dat/Chapter25_dat_large.csv"))
dat.small <- as.matrix(read.csv("dat/Chapter25_dat_small.csv"))

K <- ncol(Q)
J <- nrow(Q)
MAXJ <- 15


# -----------------------------------------
#　Simulation 1

fit.param <- GDINA(
  dat = dat.large,
  Q = Q,
  model = "DINA",
  verbose = 0
)

fits_sim1 <- list(
  PWKL = fit.param,
  MPWKL = fit.param,
  GDI = fit.param
)

sim1 <- run_cdcat_parallel(
  methods = c("PWKL", "MPWKL", "GDI"),
  fits = fits_sim1,
  dat_v = dat.v,
  Q = Q,
  MAXJ = MAXJ
)

# Extract estimated attributes and exposure rates
sim1_alphas <- lapply(sim1$results, extract_alpha)
sim1_exposure <- lapply(sim1$results, extract_exposure_rate, J = J)

# Compute metrics
sim1_metrics <- data.frame(
  method = c("PWKL", "MPWKL", "GDI"),
  rbind(
    compute_metrics(sim1_alphas$PWKL, sim1_exposure$PWKL, sim1$timings$GDI, 
                    as.numeric(sim1$timings$GDI["elapsed"]), att.v),
    compute_metrics(sim1_alphas$MPWKL, sim1_exposure$MPWKL, sim1$timings$MPWKL, 
                    as.numeric(sim1$timings$GDI["elapsed"]), att.v),
    compute_metrics(sim1_alphas$GDI, sim1_exposure$GDI, sim1$timings$GDI, 
                    as.numeric(sim1$timings$GDI["elapsed"]), att.v)
  )
)

# Plot settings
sim1_methods <- c("PWKL", "MPWKL", "GDI")
sim1_linetype <- c("GDI" = "solid", "MPWKL" = "dashed", "PWKL" = "dotted")

# PCV trajectory plot
p_sim1_pcv <- plot_pcv_trajectories(
  cdcat_results = setNames(sim1$results, sim1_methods),
  alpha_true = att.v,
  method_labels = sim1_methods,
  linetype_map = sim1_linetype
)
print(p_sim1_pcv)

# Item exposure rate plot
p_sim1_exposure <- plot_item_exposure(
  exposure_rates = sim1_exposure,
  J = J,
  method_levels = sim1_methods
)
print(p_sim1_exposure)


# -----------------------------------------
# Simulation 2

fit.gdi <- GDINA(
  dat = dat.small,
  Q = Q,
  model = "DINA",
  verbose = 0
)

gnpc <- cdmTools::GNPC(
  dat = dat.small,
  Q = Q,
  verbose = 0
)

fits_sim2 <- list(GDI = fit.gdi, NPS = NULL, GNPS = gnpc)

sim2 <- run_cdcat_parallel(
  methods = c("GDI", "NPS", "GNPS"),
  fits = fits_sim2,
  dat_v = dat.v,
  Q = Q,
  MAXJ = MAXJ
)

# Extract estimated attributes and exposure rates
sim2_alphas <- lapply(sim2$results, extract_alpha, use_alpha_field = FALSE)
sim2_exposure <- lapply(sim2$results, extract_exposure_rate, J = J)

# Compute metrics
sim2_metrics <- data.frame(
  method = c("GDI", "NPS", "GNPS"),
  rbind(
    compute_metrics(sim2_alphas$GDI, sim2_exposure$GDI, sim2$timings$GDI, 
                    as.numeric(sim2$timings$GDI["elapsed"]), att.v),
    compute_metrics(sim2_alphas$NPS, sim2_exposure$NPS, sim2$timings$NPS, 
                    as.numeric(sim2$timings$GDI["elapsed"]), att.v),
    compute_metrics(sim2_alphas$GNPS, sim2_exposure$GNPS, sim2$timings$GNPS, 
                    as.numeric(sim2$timings$GDI["elapsed"]), att.v)
  )
)

# Plot settings
sim2_methods <- c("GDI", "NPS", "GNPS")
sim2_linetype <- c("GDI" = "solid", "GNPS" = "dashed", "NPS" = "dotted")

# PCV trajectory plot
p_sim2_pcv <- plot_pcv_trajectories(
  cdcat_results = setNames(sim2$results, sim2_methods),
  alpha_true = att.v,
  method_labels = sim2_methods,
  linetype_map = sim2_linetype
)
print(p_sim2_pcv)

# Item exposure rate plot
p_sim2_exposure <- plot_item_exposure(
  exposure_rates = sim2_exposure,
  J = J,
  method_levels = sim2_methods
)
print(p_sim2_exposure)
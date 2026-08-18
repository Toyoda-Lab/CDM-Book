##### Chapter12

library(GDINA)

### CDM analysis of the differential test

# Load data
dat <- read.csv("dat/differential_01.csv", header = TRUE, check.names = FALSE)
Q   <- read.csv("dat/Q_differential_01.csv", header = TRUE, check.names = FALSE)

dat <- as.matrix(dat)
Q   <- as.matrix(Q)

#Define attribute structure
# a1 -> a2, a1 -> a3, a1 -> a4, a3 -> a5, a4 -> a5
diverg <- list(
  c(1, 2),
  c(1, 3),
  c(1, 4),
  c(3, 5),
  c(4, 5)
)

struc <- att.structure(diverg, K = 5)

# Estimation using the DINA model
fit_dina <- GDINA(
  dat = dat,
  Q = Q,
  model = "DINA",
  att.str = struc$att.str,
  verbose = 1
)

print(summary(fit_dina))

# Estimated item parameters
gs_est <- coef(fit_dina, what = "gs")
print(gs_est)

# Success probabilities for each item (by reduced attribute patterns)
itemprob_est <- coef(fit_dina, what = "itemprob")
print(itemprob_est)

# Estimation of examinees' attribute mastery patterns
# EAP estimation
att_EAP <- personparm(fit_dina, what = "EAP")

# MAP estimation
att_MAP <- personparm(fit_dina, what = "MAP")

# Marginal mastery probabilities
mp <- personparm(fit_dina, what = "mp")

print(att_EAP[1:min(10, nrow(att_EAP)), ])
print(att_MAP[1:min(10, nrow(att_MAP)), ])
print(mp[1:min(10, nrow(mp)), ])


### CDM analysis of the differential test (without constraints)

# Estimation using the DINA model (without constraints)
fit_dina_free <- GDINA(
  dat = dat,
  Q = Q,
  model = "DINA",
  verbose = 1
)

print(summary(fit_dina_free))

# Estimated item parameters
gs_est <- coef(fit_dina_free, what = "gs")
print(gs_est)

# Success probabilities for each item
itemprob_est <- coef(fit_dina_free, what = "itemprob")
print(itemprob_est)

# Estimation of examinees' attribute mastery patterns
# EAP estimation
att_EAP <- personparm(fit_dina_free, what = "EAP")

# MAP estimation
att_MAP <- personparm(fit_dina_free, what = "MAP")

# Marginal mastery probabilities
mp <- personparm(fit_dina_free, what = "mp")

print(att_EAP[1:min(10, nrow(att_EAP)), ])
print(att_MAP[1:min(10, nrow(att_MAP)), ])
print(mp[1:min(10, nrow(mp)), ])

# Comparison using information criteria
AIC(fit_dina)
BIC(fit_dina)

AIC(fit_dina_free)
BIC(fit_dina_free)

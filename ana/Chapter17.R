###
###Introduction to cognitive diagnostic models
###

###############Chapter 17
library(GDINA)
dat <- read.csv("dat/fouroperation_01.csv",header=T)
Q   <- read.csv("dat/Q_fouroperation_01.csv",header=T)

# 1. Intercept-only approach (Rasch)
mod_intercept <- GDINA(dat = dat, Q = Q, model = "DINA",
                       att.dist = "higher.order", higher.order = list(model = "Rasch"))

# 2. Common slope approach (1PL)
mod_common_slope <- GDINA(dat = dat, Q = Q, model = "DINA",
                          att.dist = "higher.order", higher.order = list(model = "1PL"))

# 3. Varied slope approach (2PL)
mod_varied_slope <- GDINA(dat = dat, Q = Q, model = "DINA",
                          att.dist = "higher.order", higher.order = list(model = "2PL"))

# 4. Standard DINA model (Saturated)
mod_dina <- GDINA(dat = dat, Q = Q, model = "DINA")

# Extract slopes (lambda 1) and intercepts (lambda 0)
coef(mod_intercept    , "lambda", digits = 3)
coef(mod_common_slope , "lambda", digits = 3)
coef(mod_varied_slope , "lambda", digits = 3)

# model selection
anova(mod_intercept, mod_common_slope, mod_varied_slope, mod_dina)

# Extract estimates from the best-fitting model (Common Slope)
theta  <- personparm(mod_common_slope, "HO") # Higher-order ability
alpha  <- personparm(mod_common_slope)       # Attribute patterns
scores <- rowSums(dat)                       # Sum scores

# Combine for diagnostic analysis
summary_df <- data.frame(ID = 1:nrow(theta), Score = scores, theta = theta[,1], alpha)

# Compare students with identical sum scores (e.g., Score = 4)
score_4_students <- summary_df[summary_df$Score == 4, ]
head(score_4_students, n=10)



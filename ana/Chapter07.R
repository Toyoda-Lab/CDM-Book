###
############### Chapter07_LCDM
###

# If GDINA is not installed, run:
# install.packages("GDINA")

library(GDINA)

# -----------------------------
# 1) Read data
# -----------------------------
dat <- read.csv("dat/Chapter07_data.csv")

# -----------------------------
# 2) Define the Q-matrix (must match the simulation)
# -----------------------------
Q <- matrix(
  c(1, 0,   # Item1 -> A1 only
    1, 1,   # Item2 -> A1 + A2
    1, 1,   # Item3 -> A1 + A2
    0, 1,   # Item4 -> A2
    1, 0),  # Item5 -> A1
  nrow = 5, byrow = TRUE
)
item_names <- paste0("Item", 1:nrow(Q))
colnames(Q) <- c("A1", "A2")
rownames(Q) <- item_names 
Q

# -----------------------------
# 2) Fit GDINA (logit link) directly
# -----------------------------
fit1_lcdm <- GDINA(
  dat = dat,
  Q   = Q,
  model = "logitGDINA",     # LCDM（logit-GDINA）
  att.dist = "saturated",   # The proportions of the four latent classes (00, 10, 01, and 11) were freely estimated.
  verbose = 0,
  mono.constraint = TRUE
)
print(summary(fit1_lcdm))

# -----------------------------
# 3) Build a design matrix list (one design matrix per item)
# -----------------------------
D <- lapply(rowSums(Q), designmatrix, model = "GDINA")

# Option 1: by index (Item2 is the 2rd item)
D[[2]] <- D[[2]][, 1:3, drop = FALSE]  # drop the 4th column (A1*A2)

# Option 2: by name (if the list has names like "Item1", "Item2", ...)
# D[["Item2"]] <- D[["Item2"]][, 1:3, drop = FALSE]

# Check
D[[2]]

# -----------------------------
# 4) Fit LCDM (logit link) using UDF + design.matrix
# -----------------------------
fit2_lcdm <- GDINA(
  dat = dat,
  Q = Q,
  model = "UDF",
  design.matrix = D,
  linkfunc = "logit",
  control = list(conv.type = "neg2LL"),
  solver = "slsqp",
  mono.constraint = TRUE
)
print(summary(fit2_lcdm))

# Table7.1 Print delta parameters (item-by-item)
print(coef(fit1_lcdm, what = "delta",withSE = TRUE))
print(coef(fit2_lcdm, what = "delta",withSE = TRUE))

# Table7.2 Print item success probabilities of each attribute pattern
print(coef(fit1_lcdm, what = "LCprob"))
print(coef(fit2_lcdm, what = "LCprob"))

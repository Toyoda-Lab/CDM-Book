############################################################
# Ch23_MCDINA.R
############################################################

# If GDINA is not installed, run:
# install.packages("GDINA")

library(GDINA)

# -----------------------------
# 1) Read data
# -----------------------------
dat <- read.csv("dat/chapter23_data.csv",header=T)
dat <- as.matrix(dat)
storage.mode(dat) <- "double"

# -----------------------------------------
# 2)  Qc for MCmodel()
# uncoded categories are NOT included
# -----------------------------------------
Qc <- rbind(
  # Item 1
  c(1, 1, 0,0,1),
  c(1, 2, 1,1,1),
  c(1, 3, 0,1,1),
  
  # Item 2
  c(2, 1, 0,0,1),
  c(2, 2, 1,0,1),
  c(2, 3, 1,1,1),
  
  # Item 3
  c(3, 1, 0,1,1),
  c(3, 3, 1,1,1),
  
  # Item 4
  c(4, 3, 1,1,1)
)

colnames(Qc) <- c("Item", "cat", "a1", "a2", "a3")

# key categories
key <- c(2, 3, 3, 3)

# -----------------------------
# 2) Fit MCDINA
# -----------------------------
fit_MCDINA <- MCmodel(dat = dat, Qc = Qc, key = key)

# -----------------------------
# 3) Output
# -----------------------------
print(fit_MCDINA$testfit)

for (j in 1:4) {
  cat("\n--- Item", j, "---\n")
  print(round(fit_MCDINA$prob.parm[[j]], 3))
}


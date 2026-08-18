###############Chapter 18
# If GDINA is not installed, run:
# install.packages("GDINA")
library(GDINA)

dat <- as.matrix(read.csv("dat/fouroperation_18.csv",header=T))
Q   <- as.matrix(read.csv("dat/Q_fouroperation_18.csv",header=T))

# SISM
set.seed(1234)
fit <- GDINA(dat = dat,Q = Q,model = "SISM",no.bugs = 3)

# Estimated item parameters (Table 18.1)
LC <- coef(fit, what = "LCprob")
A  <- attributepattern(ncol(Q))

sism_tab <- data.frame(
  item = seq_len(nrow(Q)),
  t(sapply(1:nrow(Q), function(j) {
    skill_idx <- which(Q[j, 1:4] == 1)
    bug_idx   <- which(Q[j, 5:7] == 1) + 4
    
    h   <- if (length(skill_idx)) rowSums(A[, skill_idx, drop = FALSE]) == length(skill_idx) else rep(TRUE, nrow(A))
    bug <- if (length(bug_idx))   rowSums(A[, bug_idx, drop = FALSE]) > 0 else rep(FALSE, nrow(A))
    
    p <- LC[j, ]
    
    c(
      hj       = mean(p[h & !bug]),
      omegaj   = if (any(h & bug)) mean(p[h & bug]) else NA,
      gj       = if (any(!h & !bug)) mean(p[!h & !bug]) else NA,
      epsilonj = if (any(!h & bug)) mean(p[!h & bug]) else NA
    )
  }))
)

(data.frame(item = sism_tab$item,round(sism_tab[, -1], 3)))

# Attribute prevalence (Table 18.2)
setNames(round(unlist(extract(fit, "prevalence"))[8:14], 3), colnames(Q)[1:7])

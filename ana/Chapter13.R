###
###Introduction to cognitive diagnostic models
###

###############Chapter 13
library(GDINA)
library(CDM)
fraction_01 <- read.csv("dat/fraction_01.csv",header=T)
Qf_01       <- read.csv("dat/Q_fraction_01.csv",header=T)
Qf_miss     <- Qf_01
Qf_miss[7,] <- c(0,0,1)
Qf_miss[4,] <- c(0,1,1)

# DINA model
mod_miss1   <- GDINA(dat = fraction_01, Q = Qf_miss, model = "DINA")

# Iterative Q-Matrix Validation
sugQ1 <- Qval(mod_miss1, method = "PVAF", eps =-1,
              iter = "item", iter.args = list(verbose = TRUE))
sugQ1

# model fit
modelfit(mod_miss1)
mod_miss2 <- gdina(fraction_01, q.matrix=Qf_miss, rule="DINA" )
round(mod_miss2$itemfit.rmsea,3)

# slip & guessing parameters
(est_param <- coef(mod_miss1,what = "gs"))

#  Iterative Q-Matrix Validation process
## Initialization
curr_Q         <- Qf_miss  
history_Q      <- list()   
history_PVAF   <- list() 
history_eps    <- c()
history_IQ_val <- list()
max_iter       <- 50
iter           <- 1
converged      <- FALSE

## Start iterative refinement loop
while(!converged && iter <= max_iter) {
  # Fit the DINA model
  fit      <- GDINA(dat = fraction_01, Q = curr_Q, model = "DINA", verbose = FALSE)
  
  # Perform Q-matrix validation using the PVAF method
  qval_res <- Qval(fit, method = "PVAF", eps = -1, iter = "none")
  
  # Extract validation results
  pvaf_matrix <- extract(qval_res, "PVAF")   
  sug_Q       <- extract(qval_res, "sug.Q")    
  cutoff      <- extract(qval_res, "eps")      
  
  # Record history
  history_Q[[iter]] <- curr_Q
  history_PVAF[[iter]] <- pvaf_matrix
  history_eps[iter] <- cutoff
  
  # Calculate Item Quality (IQ) index: (1 - slip) - guessing
  est_param <- coef(fit, what = "gs")
  current_iqs <- (1 - est_param[, "slip"]) - est_param[, "guessing"]
  history_IQ_val[[iter]] <- current_iqs
  
  # Identify items with discrepancies between current and suggested Q-matrix
  diff_rows <- which(rowSums(curr_Q != sug_Q) > 0)
  
  if (length(diff_rows) == 0) {
    # Convergence reached: No further modifications suggested
    converged <- TRUE
    cat("\nConverged. Total iterations:", iter, "\n")
  } else {
    # Select the item with the lowest PVAF among those requiring modification
    target_item <- diff_rows[which.min(pvaf_matrix[diff_rows])]
    
    # Update the Q-matrix for the target item
    curr_Q[target_item, ] <- sug_Q[target_item, ]
    
    # Log progress
    cat(sprintf("Iteration %d: Updated Item %d (PVAF: %.4f, Cutoff: %.4f)\n", 
                iter, target_item, pvaf_matrix[target_item], cutoff))
    
    iter <- iter + 1
  }
}

## IQ at 1step
mean(history_IQ_val[[1]])

## cut off at 1step
history_eps[1]

## PVAF at 1step
t(history_PVAF[[1]])


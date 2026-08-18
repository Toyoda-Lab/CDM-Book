###
###Introduction to cognitive diagnostic models
###

###############Chapter 16
# If cmdstanr is not installed, run:
# install.packages("cmdstanr")
library(cmdstanr)

dat   <- as.matrix(read.csv("dat/fraction_01.csv", header = T))
Q     <- as.matrix(read.csv("dat/Q_fraction_01.csv", header = T))
alpha <- as.matrix(read.csv("dat/alpha_fraction_01.csv", header = T))

# Prepare the data list for Stan 
data <- list(I = nrow(dat),J = ncol(dat),K = ncol(Q),C = nrow(alpha),
             x = dat, Q = Q, alpha = alpha)

### NIDA
# Compile the Stan model and run MCMC sampling
model <- cmdstan_model("stan/Chapter16_NIDA.stan")
fit <- model$sample(data = data, seed = 1234, parallel_chains = 4)

# EAP estimates of attribute profiles 
mu <- colMeans(as.matrix(fit$draws("att_pat", format = "draws_matrix")))
EAP <- matrix(mu, nrow = data$I, ncol = data$K)  
# Classify mastery at 0.5 (Equation 16.22)
(att.pat <- 1L * (EAP > 0.5))

# guessing/slip parameters (Table 16.1)
cols <- c("variable","mean","sd","q2.5","q5","q50","q95","q97.5")
gs <- fit$summary(c("slip","guess"), "mean","sd",~posterior::
                    quantile2(., probs=c(.025,.05,.5,.95,.975)))[, cols]
gs[,-1] <- lapply(gs[,-1], \(x) sprintf("%.3f", round(x, 3)))
gs

# phc

# Draw a PHC curve for whether a is c larger (or smaller) than b
# seq01: a vector for the x-axis (threshold point c), e.g. seq(0, 1.2, 0.05)
# a, b: random vectors approximating the posterior distributions; used to compute PHC for a - b > c or a - b < c
# If you want to use only a, set b = 0.
# If cc = "gtc", it means a - b > c; if cc = "rope", it means abs(a - b) < c;
# otherwise (expected to be "ltc"), it means a - b < c
# If byoga = "yes", draw the PHC curve; otherwise, output the PHC values
# xlab = "", ylab = "", cex.lab = 2.2, cex.axis = 1.5, lwd = 1.5
# Returns a PHC vector
phc01<-function(seq01, a, b=0
                , cc="gtc", byoga="yes", dedits=3,lwd=2,lty=1,
                xlab="" ,ylab="",cex.lab=2.2, cex.axis=1.5){
  av<-numeric(length(seq01))
  j<-0
  if (cc == "gtc") {
    for(c in seq01){ j<-j+1; av[j]<-mean(a-b>c);}
  }else if(cc == "rope"){
    for(c in seq01){ j<-j+1; av[j]<-mean(abs(a-b)<c);}
  }else{
    for(c in seq01){ j<-j+1; av[j]<-mean(a-b<c);}
  }
  names(av)<-seq01
  if (byoga=="yes") {
    plot(seq01,av,lwd=lwd,lty=lty,type="l",ylab="",ylim=c(0,1),
         xlab=xlab,xlim=range(seq01),cex.lab=cex.lab,cex.axis=cex.axis)
    grid(lwd=1.5)
    return(invisible(round(av,dedits)))
  }
  return(round(av,dedits))
}

# phc table and curve of g3 (Table 16.3, Figure 16.1)
g3 <- as.numeric(fit$draws("guess[3]", format = "draws_matrix"))
phc01(seq(0.04,0.18,0.02), g3, 0, cc="ltc", cex.axis=0.8, lwd=1.0, byoga="no")
phc01(seq(0.04,0.18,0.02), g3, 0, cc="ltc", cex.axis=0.8, lwd=1.0, byoga="yes")

# joint attribute distribution (Table 16.4)
vc <- fit$summary("Vc", "mean")
vc$mean <- sprintf("%.3f", round(vc$mean, 3))
vc # Vc[1:8] in order: 000, 100, 010, 001, 110, 101, 011, 111

data { 
  int<lower=1>    n;                   // Number of examinees 
  int<lower=1>    m;                   // Number of variables
  int<lower=1>    t;                   // Number of latent traits
  array[n, m] int<lower=1, upper=5> x; // Data
  array[m] int<lower=1, upper=t> K;    // Positive trait
  array[m] int<lower=1, upper=t> L;    // Negative trait
}
transformed data {
  real<lower=0.05>   a;                // Common discrimination parameter
  int<lower=2>    C;                   // Number of response categories
  a=1;
  C=5;
}
parameters {
  array[n, t] real   theta;            // Examinee parameters
  array[t]    real   Sodes;            // Social desirability
  real<lower=0.05>   b;                // Distance between thresholds
}
model {
  vector[C]     pro;                   // Response probabilities
  vector[4]     baf;                   // Probability buffer
  real         temp;                   // Temporary calculation buffer
  b~normal(1.7,0.03);
  for(i in 1:n)  {                // Prior distribution for examinee parameters
    for(j in 1:t)  {
      theta[i,j]~normal(0,1);
    }  
  }
  for(i in 1:t)  {                // Prior distribution for social desirability
      Sodes[i]~normal(0,0.7);
  }  
  for(i in 1:n)  {
    for(j in 1:m)  {
      temp=(theta[i,K[j]]+Sodes[K[j]])-(theta[i,L[j]]+Sodes[L[j]]);
      baf[1]=inv_logit(a*(temp+(1.5*b)));
      baf[2]=inv_logit(a*(temp+(0.5*b)));
      baf[3]=inv_logit(a*(temp-(0.5*b)));
      baf[4]=inv_logit(a*(temp-(1.5*b)));
      pro[1]=1      - baf[1];
      pro[2]=baf[1] - baf[2];
      pro[3]=baf[2] - baf[3];
      pro[4]=baf[3] - baf[4];
      pro[5]=baf[4];
      x[i,j] ~ categorical(pro);
    }
  }
}


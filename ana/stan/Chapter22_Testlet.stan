data {
  int<lower=1> I;
  int<lower=1> J;
  int<lower=1> K;
  int<lower=1> C;

  int<lower=1> M_obs;                         
  int<lower=1> M_gamma;                       

  array[I, J] int<lower=0, upper=1> X;
  array[J, K] int<lower=0, upper=1> Q;
  array[C, K] int<lower=0, upper=1> A;
  array[J] int<lower=1, upper=M_obs> d;

  array[M_obs] int<lower=0, upper=1> has_gamma;      
  array[M_obs] int<lower=0, upper=M_gamma> gamma_id; 
}

transformed data {
  array[C, J] int<lower=0, upper=1> eta;

  for (c in 1:C) {
    for (j in 1:J) {
      eta[c, j] = 1;
      for (k in 1:K) {
        if (Q[j, k] == 1 && A[c, k] == 0)
          eta[c, j] = 0;
      }
    }
  }
}

parameters {
  simplex[C] pi;
  vector[J] beta0;
  vector<lower=0>[J] beta1;

  vector<lower=0>[M_gamma] sigma_gamma;
  matrix[I, M_gamma] gamma_raw;
}

model {
  pi ~ dirichlet(rep_vector(1.0, C));
  beta0 ~ normal(-1, 1.0);
  beta1 ~ normal(0, 1.0);
  sigma_gamma ~ normal(0, 1.0);
  to_vector(gamma_raw) ~ std_normal();

  for (i in 1:I) {
    vector[C] lp;

    for (c in 1:C) {
      lp[c] = log(pi[c]);

      for (j in 1:J) {
        real linpred;
        linpred = beta0[j] + beta1[j] * eta[c, j];

        if (has_gamma[d[j]] == 1)
          linpred += sigma_gamma[gamma_id[d[j]]] * gamma_raw[i, gamma_id[d[j]]];

        lp[c] += bernoulli_logit_lpmf(X[i, j] | linpred);
      }
    }

    target += log_sum_exp(lp);
  }
}

generated quantities {
  matrix[I, M_gamma] gamma;

  for (i in 1:I) {
    for (g in 1:M_gamma) {
      gamma[i, g] = sigma_gamma[g] * gamma_raw[i, g];
    }
  }
}

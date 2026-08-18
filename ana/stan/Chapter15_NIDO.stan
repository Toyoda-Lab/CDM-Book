data {
  int<lower=1> I;     // person
  int<lower=1> J;     // items
  int<lower=1> K;     // attributes
  int<lower=1> C;     // number of attribute patterns
  array[I, J] int<lower=0,upper=1> x;     // responses: 0/1
  array[J, K] int<lower=0,upper=1> Q;     // Q-matrix: 0/1
  array[C, K] int<lower=0,upper=1> alpha; // attribute patterns (A-matrix)
}

parameters {
  simplex[C] Vc;     // class proportions
  vector[K] tau;     // tau_k
  vector<lower=0>[K] beta;    // beta_k
}

transformed parameters {
  vector[C] log_Vc = log(Vc);
  matrix[J, C] Y;

  for (j in 1:J) {
    for (c in 1:C) {
      real y = 0;
      for (k in 1:K) {
        y += (tau[k] + beta[k] * alpha[c, k]) * Q[j, k];
      }
      Y[j, c] = y;
    }
  }
}

model {
  Vc ~ dirichlet(rep_vector(1.0, C));
  
  tau  ~ normal(0, 3);      // だいたい [-10,10] をカバー
  beta ~ normal(0, 3);      // 下限制約(0)と併用（<lower=0>）
  //tau  ~ uniform(-10, 10);
  //beta ~ uniform(0, 10);

  // --- likelihood (marginalize over attribute patterns) ---
  for (i in 1:I) {
    row_vector[C] ps; // log weight for each class c
    for (c in 1:C) {
      real ll = 0;
      for (j in 1:J) {
        ll += bernoulli_logit_lpmf(x[i, j] | Y[j, c]);
      }
      ps[c] = log_Vc[c] + ll;
    }
    target += log_sum_exp(ps);
  }
}

generated quantities {
  matrix[J, C] P;     // p_{jc} = Pr(x=1 | pattern c)

  for (j in 1:J) {
    for (c in 1:C) {
      P[j, c] = inv_logit(Y[j, c]);
    }
  }
}

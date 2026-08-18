data {
  int<lower=1> I;                   
  int<lower=1> J;                      
  int<lower=1> K;                      
  int<lower=1> C;                     
  array[I, J] int<lower=0,upper=1> x; 
  array[J, K] int<lower=0,upper=1> Q;
  array[C, K] int<lower=0,upper=1> alpha;
}

parameters {
  simplex[C] Vc;
  vector<lower=0,upper=1>[K] slip;
  vector<lower=0,upper=1>[K] guess;
}

transformed parameters {
  vector[C] log_Vc = log(Vc);
  matrix[J, C] pi;
  matrix[J, C] log_pi;
  matrix[J, C] log1m_pi;
  vector[K] p0 = guess;
  vector[K] p1 = 1 - slip;

  for (j in 1:J) {
    for (c in 1:C) {
      real p = 1.0;
      for (k in 1:K) if (Q[j, k] == 1)
        p *= (alpha[c, k] == 1) ? p1[k] : p0[k];
      pi[j, c] = p;
    }
  }
  log_pi   = log(pi);
  log1m_pi = log1m(pi);
}

model {
  Vc ~ dirichlet(rep_vector(1.0, C));
  slip  ~ beta(5, 25);
  guess ~ beta(5, 25);

  for (k in 1:K) 
    if (guess[k] >= 1 - slip[k]) target += negative_infinity();
    
  for (i in 1:I) {
    vector[C] ps;
    for (c in 1:C) {
      real ll = 0;
      for (j in 1:J) {
        ll += x[i, j] * log_pi[j, c] + (1 - x[i, j]) * log1m_pi[j, c];
      }
      ps[c] = log_Vc[c] + ll;
    }
    target += log_sum_exp(ps);
  }
}

generated quantities {
  matrix[I, K] att_pat;

  for (i in 1:I) {
    vector[C] ps;   
    vector[C] w;
    for (c in 1:C) {
      real ll = 0;
      for (j in 1:J) {
        ll += x[i, j] * log_pi[j, c] + (1 - x[i, j]) * log1m_pi[j, c];
      }
      ps[c] = log_Vc[c] + ll;   
    }
    w = softmax(ps);            
    for (k in 1:K) {
      real s = 0;
      for (c in 1:C) s += w[c] * alpha[c, k];
      att_pat[i, k] = s;
    }
  }
}

//Model: AR[1]. We model z_t = log c_t/tau_t in a AR[1] model. Variance is time-dependent and inv-Gamma distributed, where parameters are within given interval (which improves convergence); 

data {
  int I; 
  int N; 
  int T; 
  array[I] int<lower=1, upper=N> i2n;  
  array[I] int<lower=1, upper=T> i2t; 
  vector[I] Y;
  vector[T] tau;
  int Ta; 
  vector[Ta] Ya;
  int Tp; 
}

parameters {
  array[N] vector[T] mu; 
  vector[Ta] mua;  
  vector<lower=-2, upper=2>[N] phi1;
  vector[N] delta;
  real<lower=-2, upper=2> phi1_a; 
  real delta_a; 
  real delta_field;
  real phi1_field;
  real<lower=0> s_y; 
  real<lower=0> s_delta;
  real<lower=0> s_phi1;
  real<lower=0> s_mu;
  real<lower=0, upper=3> smu_alpha;
  real<lower=0, upper=1> smu_beta;
}

model {
  phi1[1:N] ~ normal(phi1_field, s_phi1);
  phi1_a ~ normal(phi1_field, s_phi1);
  delta[1:N] ~ normal(delta_field, s_delta);
  delta_a ~ normal(delta_field, s_delta);
  s_mu ~ inv_gamma(smu_alpha,smu_beta);
  for (n in 1:N) {
    mu[n,2:T] ~ normal(delta[n] + phi1[n]*mu[n,1:(T-1)],s_mu); 
  }
  mua[2:Ta] ~ normal(delta_a + phi1_a*mua[1:(Ta-1)],s_mu);
  for (i in 1:I) {
    Y[i] ~ normal(mu[i2n[i], i2t[i]], s_y);
  } 
  Ya[1:Ta] ~ normal(mua[1:Ta], s_y); 
}

// Posterior
generated quantities {
  vector[Ta+Tp] ypa_all;
  vector[Ta+Tp] mu_all;
  vector[Ta+Tp] cost_all;
  mu_all[1:Ta] = mua[1:Ta];
  ypa_all[1:Ta] = Ya[1:Ta];
  cost_all[1:Ta] = exp(Ya[1:Ta]) .*tau[1:Ta];
  for (t in 1:Tp) {
    mu_all[Ta+t] = normal_rng(delta_a + phi1_a*mu_all[Ta+t-1], s_mu);
    ypa_all[Ta+ t] = normal_rng(mu_all[Ta+t], s_y);
    cost_all[Ta+t] = exp(ypa_all[Ta+ t])*tau[Ta+t];  
  }
}

//Model: AR[2]. We model z_t = log c_t/tau_t in a AR[2] model, where convergence criteria on parameters give complex factors region, for periodic case. Variance is time-dependent and inv-Gamma distributed. Parameters are within limited interval (which improves convergence); 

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
  vector<lower=-1, upper=-phi1^2/4>[N] phi2;
  vector[N] delta;
  real<lower=-2, upper=2> phi1_a; 
  real<lower=-1, upper=-phi1_a^2/4> phi2_a;
  real delta_a; 
  real delta_field;
  real phi1_field;
  real phi2_field;
  real<lower=0> s_y; 
  real<lower=0> s_delta;
  real<lower=0> s_phi1;
  real<lower=0> s_phi2;
  array[T] real<lower=0> s_mu;
  real<lower=0, upper=5> smu_alpha;
  real<lower=0, upper=1> smu_beta;
}

model {
  phi1[1:N] ~ normal(phi1_field, s_phi1);
  phi2[1:N] ~ normal(phi2_field, s_phi2);
  phi1_a ~ normal(phi1_field, s_phi1);
  phi2_a ~ normal(phi2_field, s_phi2);
  delta[1:N] ~ normal(delta_field, s_delta);
  delta_a ~ normal(delta_field, s_delta);
  s_mu[1:T] ~ inv_gamma(smu_alpha,smu_beta);
  for (n in 1:N) {
    mu[n,3:T] ~ normal(delta[n] + phi1[n]*mu[n,2:(T-1)] + phi2[n]*mu[n,1:(T-2)],s_mu[3:T]); 
  }
  mua[3:Ta] ~ normal(delta_a + phi1_a*mua[2:(Ta-1)] + phi2_a*mua[1:(Ta-2)],s_mu[3:Ta]);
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
    mu_all[Ta+t] = normal_rng(delta_a + phi1_a*mu_all[Ta+t-1] + phi2_a*mu_all[Ta+t-2], s_mu[Ta+t]);
    ypa_all[Ta+ t] = normal_rng(mu_all[Ta+t], s_y);
    cost_all[Ta+t] = exp(ypa_all[Ta+ t])*tau[Ta+t];  
  }
}

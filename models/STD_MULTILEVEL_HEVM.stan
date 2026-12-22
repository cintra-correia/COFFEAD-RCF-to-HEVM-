//Model: Standard Multilevel

data {
  int I;
  int N;
  vector[I] X;
  vector[I] Y;
  array[I] int<lower=1, upper=N> i2n;
}

parameters {
  real b_field;
  vector[N] b_diff;
  real<lower=0> s_b;
  real<lower=0> s_y;
}

transformed parameters {
  vector[N] b = b_field + b_diff[1:N];
}

model {
  b_diff[1:N] ~ normal(0, s_b);
  Y[1:I] ~ normal(b[i2n] .* X[1:I], s_y);
}


data {
  int<lower=1> N;              // Number of aggregated rows/groups
  int<lower=1> K;              // Number of predictors (including intercept)
  matrix[N, K] X;              // Design matrix
  array[N] int<lower=0> n;     // Total trials per group
  array[N] int<lower=0> y;     // Successes per group
}

parameters {
  vector[K] beta;              // Regression coefficients
}

model {
  // Weakly informative priors
  beta ~ normal(0, 10);
  
  // Binomial likelihood on the logit scale
  y ~ binomial_logit(n, X * beta);
}

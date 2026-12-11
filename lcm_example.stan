
data {
  int<lower=1> N;
  array[N, 2] int<lower=0, upper=1> T;
  array[N] int<lower=0, upper=1> Y;
}

parameters {
  real<lower=0, upper=1> prev;
  vector<lower=0, upper=1>[2] se;
  vector<lower=0, upper=1>[2] sp;

  real alpha;
  real beta;
}

model {
  // Priors
  prev ~ beta(1, 1);

  se ~ beta(8, 2);
  sp ~ beta(8, 2);

  alpha ~ normal(0, 2.5);
  beta ~ normal(0, 2.5);

  // Joint likelihood, marginalising over D
  for (i in 1:N) {
    real lp_disease;
    real lp_no_disease;

    // D = 1
    lp_disease =
      log(prev)
      + bernoulli_lpmf(T[i, 1] | se[1])
      + bernoulli_lpmf(T[i, 2] | se[2])
      + bernoulli_logit_lpmf(Y[i] | alpha + beta);

    // D = 0
    lp_no_disease =
      log1m(prev)
      + bernoulli_lpmf(T[i, 1] | 1 - sp[1])
      + bernoulli_lpmf(T[i, 2] | 1 - sp[2])
      + bernoulli_logit_lpmf(Y[i] | alpha);

    target += log_sum_exp(lp_disease, lp_no_disease);
  }
}

generated quantities {
  real OR = exp(beta);
}

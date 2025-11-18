data {
  int<lower=1> N_subjects;
  int<lower=1> N_trials;
  int<lower=1> A;

  int<lower=1, upper=A> choice[N_subjects, N_trials];
  real<lower=0, upper=1> reward[N_subjects, N_trials];
}

parameters {
  real<lower=0, upper=1> alpha[N_subjects];  // learning rate
  real<lower=0> beta[N_subjects];           // inverse temperature
}

model {
  for (s in 1:N_subjects) {
    vector[A] Q;
    Q = rep_vector(0.5, A);  // or 0, whatever

    for (t in 1:N_trials) {
      vector[A] logit_p = beta[s] * Q;
      target += categorical_logit_lpmf(choice[s, t] | logit_p);

      int a = choice[s, t];
      Q[a] += alpha[s] * (reward[s, t] - Q[a]);
    }
  }

  // Weak priors
	alpha ~ beta(1,1);
  beta ~ normal(5,1);
}


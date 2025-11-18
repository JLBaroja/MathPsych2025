library('rstan')

stan_model_code <- '
functions{
	real normal_root_lpdf(real x, real mu, real sd,real k){
		return normal_lpdf(x|mu,sd)/k;
	}
	real beta_root_lpdf(real th, real a, real b, real k){
		return beta_lpdf(th|a,b)/k;
	}
}

data {
	int<lower=1> k;                               // kth rooth of the prior
  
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
		target += beta_root_lpdf(alpha[s]|1,1,k);
		target += normal_root_lpdf(beta[s]|5,1,k);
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
//	alpha ~ beta_root(1,1,k);
//  beta ~ normal_root(5,1,k);
}
'
stan_bandit_divided <- stan_model(model_code=stan_model_code)
save(stan_bandit_divided,file='stan_bandit_divided.RData')

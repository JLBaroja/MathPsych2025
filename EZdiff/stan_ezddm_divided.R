library('rstan')

stan_model_code <- '
functions{
				real normal_root_lpdf(real x, real mu, real sd,real k){
					return normal_lpdf(x|mu,sd)/k;
				}
}

data{
	int<lower=1> k;                               // kth rooth of the prior

  int<lower=0> n_obs;                           // number of total observations
	int<lower=1> n_persons;                       // number of different persons
  int<lower=1, upper=n_persons> pers[n_obs];  // person identifier
	int<lower=1> n_conditions;                         // number of different conditions
  int<lower=1, upper=n_conditions> cond[n_obs];      // condition identifier

	int<lower=0> Tdot[n_obs];    // number correct
	int<lower=1> nTrials[n_obs]; // number trials
	real<lower=0> Vdot[n_obs];   // variance RT correct
	real<lower=0> Mdot[n_obs];   // mean RT correct
}

parameters{
 real delta_prior_alpha;
 real delta_prior_nu;
 real delta_prior_tau;
 real delta_post_alpha;
 real delta_post_nu;
 real delta_post_tau;
 real<lower=0> mu_alpha;
 real mu_nu;
 real<lower=0> mu_tau;
 matrix<lower=0>[n_persons,n_conditions] alpha;   // boundary
 matrix[n_persons,n_conditions] nu;   // drift rate
 matrix<lower=0>[n_persons,n_conditions] tau; // non-decision time
}

transformed parameters{
  vector<lower=0>[n_conditions] mean_alpha;
  vector[n_conditions] mean_nu;
  vector<lower=0>[n_conditions] mean_tau;
	mean_alpha[1] = mu_alpha+delta_post_alpha/2;
	mean_alpha[2] = mu_alpha-delta_post_alpha/2;
	mean_nu[1] = mu_nu+delta_post_nu/2;
	mean_nu[2] = mu_nu-delta_post_nu/2;
	mean_tau[1] = mu_tau+delta_post_tau/2;
	mean_tau[2] = mu_tau-delta_post_tau/2;

	matrix[n_persons,n_conditions] y;
	matrix<lower=0,upper=1>[n_persons,n_conditions] Rtilde;
	matrix[n_persons,n_conditions] Mtilde;	
	matrix[n_persons,n_conditions] Vtilde;
	y = exp(-alpha.*nu);
	Rtilde = 1./(y+1);
	Mtilde = tau+(alpha./(2.*nu)).*((y-1)./(y+1));
	Vtilde = (alpha./(2.*nu^3)).*((1-2.*alpha.*nu.*y-y^2)./(y+1)^2);
}

model{
	delta_prior_alpha ~ normal_root(0,1,k);
	delta_prior_nu ~ normal_root(0,1,k);
	delta_prior_tau ~ normal_root(0,1,k);
	delta_post_alpha ~ normal_root(0,1,k);
	delta_post_nu ~ normal_root(0,1,k);
	delta_post_tau ~ normal_root(0,1,k);
	mu_alpha ~ normal_root(0,1,k);
	mu_nu ~ normal_root(0,1,k);
	mu_tau ~ normal_root(0,1,k);
	for(i in 1:n_obs){
		alpha[pers[i],cond[i]] ~ normal(mean_alpha[cond[i]],1);
		nu[pers[i],cond[i]] ~ normal(mean_nu[cond[i]],1);
		tau[pers[i],cond[i]] ~ normal(mean_tau[cond[i]],1);
		//alpha[pers[i],cond[i]] ~ normal(0,1);
		//nu[pers[i],cond[i]] ~ normal(0,1);
		//tau[pers[i],cond[i]] ~ normal(0,1);
		Tdot[i] ~ binomial(nTrials[i],Rtilde[pers[i],cond[i]]);
		Mdot[i] ~ normal(Mtilde[pers[i],cond[i]],pow(Vtilde[pers[i],cond[i]]/Tdot[i],1/2));
		Vdot[i] ~ normal(Vtilde[pers[i],cond[i]],pow((2*Vtilde[pers[i],cond[i]]^2)/(Tdot[i]-1),1/2));
	}
}
'

stan_ezddm_divided <- stan_model(model_code=stan_model_code)
save(stan_ezddm_divided,file='stan_ezddm_divided.RData')


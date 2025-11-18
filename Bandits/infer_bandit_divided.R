rm(list=ls())
library('rstan')
rstan_options(auto_write = TRUE)
options(mc.cores = 1)
set.seed(1)

#dat <- read.table(file = 'yo_dat.txt', header = T)
choice_df <- read.csv('bandit_simulated_choices.csv')
reward_df <- read.csv('bandit_simulated_rewards.csv')
choice_num <- apply(choice_df, c(1,2), function(x) ifelse(x == "left", 1, 2))
choice_m <- as.matrix(choice_num)
reward_m <- as.matrix(reward_df)
#remaining_indx <- 1:nrow(choice_df)
n_batches <- 4
batch_size <- nrow(choice_df)/n_batches
batches <- vector(mode='list',length=n_batches)
for(b in 1:n_batches){
  batches[[b]]$indexes <- ((batch_size*(b-1))+1):(batch_size*b)
#	batches[[b]]$indexes <- remaining_indx[((batch_size*(b-1))+1):(batch_size*b)]
	#remaining_indx <- remaining_indx[which(!remaining_indx%in%batches[[b]]$indexes)]
}

load('stan_bandit_divided.RData')
for(b in 1:n_batches){
	batches[[b]]$choice <- choice_m[batches[[b]]$indexes,]
	batches[[b]]$reward <- reward_m[batches[[b]]$indexes,]
	# Stan data
	stan_data <- list(
	  k = n_batches,
	  N_subjects = ncol(batches[[b]]$choice),
	  N_trials = nrow(batches[[b]]$choice),
	  A = 2,
	  choice = t(batches[[b]]$choice),
	  reward = t(batches[[b]]$reward)
	)
	fit <- sampling(stan_bandit_divided,data=stan_data,
		iter=2000,chains=3,seed=2025)
	batches[[b]]$nds <- extract(fit)
}
save(batches,file='bayes_bandit_divided.RData')

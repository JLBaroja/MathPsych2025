choice_df <- read.csv('bandit_simulated_choices.csv')
reward_df <- read.csv('bandit_simulated_rewards.csv')
# Convert choices 'left' and 'right' to 1 and 2 (numeric)
choice_num <- apply(choice_df, c(1,2), function(x) ifelse(x == "left", 1, 2))
choice <- as.matrix(choice_num)
reward <- as.matrix(reward_df)
# Stan data
stan_data <- list(
  N_subjects = ncol(choice),
  N_trials = nrow(choice),
  A = 2,
  choice = t(choice),
  reward = t(reward)
)

library('rstan')
model <- stan_model('bandit_stan_full.stan')
fit <- sampling(model,data=stan_data,iter=2000,chains=3,seed=2025)
save(fit,file='bayes_bandit_full.RData')

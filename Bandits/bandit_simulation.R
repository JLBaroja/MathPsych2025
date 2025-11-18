Q_learn <- function(alpha,Q_t,r){
 return(Q_t+alpha*(r-Q_t))
}

softmax_left <- function(Q_l,Q_r,beta){
	return(exp(beta*Q_l)/(exp(beta*Q_l)+exp(beta*Q_r)))
}

simulate_participant <- function(alpha=0.1,beta=1){
	# Probabilities of reward in each alternative
	pr_right <- 0.8
	pr_left <- 0.3
	# Number of trials
	n_trials <- 1000
	# Softmax variables
	Q_left <- 0
	Q_right <- 0
	p_left <- NA
	choice <- NA
	reward <- NA
	
	#alpha=.1
	#beta=1
	for(t in 1:n_trials){
		p_left[t] <- softmax_left(Q_left[t],Q_right[t],beta)
		choice[t] <- sample(c('left','right'),size=1,prob=c(p_left[t],1-p_left[t]))
		if(choice[t]=='left'){
			reward[t] <- rbinom(n=1,size=1,prob=pr_left)
			Q_left[t+1] <- Q_learn(alpha,Q_left[t],reward[t])
			Q_right[t+1] <- Q_right[t]}
		if(choice[t]=='right'){
			reward[t] <- rbinom(n=1,size=1,prob=pr_right)
			Q_right[t+1] <- Q_learn(alpha,Q_right[t],reward[t])
			Q_left[t+1] <- Q_left[t]}
	}
	return(list(choice=choice,reward=reward,true_alpha=alpha,true_beta=beta,
							Q_left=Q_left,Q_right=Q_right,pr_left_choice=p_left))
}

# Simulating some participants:
if(F){
	part_1 <- simulate_participant(alpha=0.2,beta=1)
	part_2 <- simulate_participant(alpha=0.5,beta=3)
	part_3 <- simulate_participant(alpha=0.8,beta=8)
	choices <- data.frame(
		participant_1=part_1$choice,
		participant_2=part_2$choice,
		participant_3=part_3$choice)
	rewards <- data.frame(
		participant_1=part_1$reward,
		participant_2=part_2$reward,
		participant_3=part_3$reward)
	write.csv(choices,file='bandit_simulated_choices.csv',row.names=F)
	write.csv(rewards,file='bandit_simulated_rewards.csv',row.names=F)
}

set.seed(2025)
alphas <- c(0.1,0.5,0.9)
betas <- c(2,5,8)
true_alpha <- NA
true_beta <- NA
choices <- data.frame(matrix(NA,nrow=1000,ncol=9))
rewards <- choices
cntr <- 0
for(a in alphas){
	for(b in betas){
		cntr <- cntr+1
		part <- simulate_participant(alpha=a,beta=b)
		choices[,cntr] <- part$choice
		rewards[,cntr] <- part$reward
		true_alpha[cntr] <- a
		true_beta[cntr] <- b
	}
}
write.csv(choices,file='bandit_simulated_choices.csv',row.names=F)
write.csv(rewards,file='bandit_simulated_rewards.csv',row.names=F)
true_param=list(t_alpha=true_alpha,t_beta=true_beta)
save(true_param,file='true_simul.RData')



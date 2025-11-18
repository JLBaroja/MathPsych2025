rm(list=ls())
library('rstan')
rstan_options(auto_write = TRUE)
options(mc.cores = 1)
set.seed(1)

#dat <- read.table(file = 'yo_dat.txt', header = T)
dat <- read.csv('vpw_formatted.csv')
dat_coll <- NULL
for(s in unique(dat$subjs)){
	for(cn in unique(dat$conds)){
		sdat <- subset(dat,subjs==s&conds==cn)
		dat_coll <- rbind(dat_coll,
			data.frame(subjs=s,conds=cn,n_trials=nrow(sdat),
				n_correct=sum(sdat$choice),
				meanRTcor=mean(sdat$rt[sdat$choice==1]),
				varRTcor=var(sdat$rt[sdat$choice==1])))
	}
}

dset <- dat_coll
observed <- list(n_obs=nrow(dset),
	n_persons=length(unique(dat$subjs)), # Global number persons
	pers=dset$subjs,
	n_conditions=2, # Global number conditions
	cond=dset$conds,
	Tdot=dset$n_correct,
	nTrials=dset$n_trials,
	Vdot=dset$varRTcor,
	Mdot=dset$meanRTcor)
load('stan_ezddm_onlydrift_full.RData')
fit <- sampling(stan_ezddm_onlydrift_full,data=observed,
	warmup=1000,iter=2000,chains=3,thin=1,seed=1)
save(fit,file='bayes_ezddm_onlydrift_full.RData')

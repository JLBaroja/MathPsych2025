rm(list=ls())
library('rstan')
rstan_options(auto_write = TRUE)
options(mc.cores = 1)
set.seed(1)

#dat <- read.table(file = 'yo_dat.txt', header = T)
dat <- read.csv('vpw_formatted.csv')
remaining_indx <- 1:nrow(dat)
n_batches <- 5
batch_size <- nrow(dat)/n_batches
batches <- vector(mode='list',length=n_batches)
for(b in 1:n_batches){
	batches[[b]]$indexes <- sample(remaining_indx,size=batch_size,replace=F)
	remaining_indx <- remaining_indx[which(!remaining_indx%in%batches[[b]]$indexes)]
}

load('stan_ezddm_onlydrift_divided.RData')
for(b in 1:n_batches){
	dat_expanded <- dat[batches[[b]]$indexes,]
	dat_coll <- NULL
	for(s in unique(dat$subjs)){
		for(cn in unique(dat$conds)){
			sdat <- subset(dat_expanded,subjs==s&conds==cn)
			dat_coll <- rbind(dat_coll,
				data.frame(subjs=s,conds=cn,n_trials=nrow(sdat),
					n_correct=sum(sdat$choice),
					meanRTcor=mean(sdat$rt[sdat$choice==1]),
					varRTcor=var(sdat$rt[sdat$choice==1])))
		}
	}
	batches[[b]]$dat <- dat_coll
	dset <- dat_coll
	observed <- list(n_obs=nrow(dset),
		n_persons=length(unique(dat$subjs)), # Global number persons
		pers=dset$subjs,
		n_conditions=2, # Global number conditions
		cond=dset$conds,
		Tdot=dset$n_correct,
		nTrials=dset$n_trials,
		Vdot=dset$varRTcor,
		Mdot=dset$meanRTcor,
		k=n_batches)
	fit <- sampling(stan_ezddm_onlydrift_divided,data=observed,
		warmup=2000,iter=4000,chains=3,thin=2,seed=1)
	batches[[b]]$nds <- extract(fit)
}
save(batches,file='bayes_ezddm_onlydrift_divided.RData')

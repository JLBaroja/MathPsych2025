rm(list=ls())
library('parallelMCMCcombine')
load('bayes_ezddm_onlydrift_divided.RData')
if(length(batches)==6)batches <- batches[-6]
recombine_ezddm <- function(shards){
	shards <- batches
	nds <- shards[[1]]$nds
	print(names(nds))
	all_nodes <- c(
		'delta_prior_alpha',
		'delta_prior_nu',
		'delta_prior_tau',
		'delta_post_alpha',
		'delta_post_nu',
		'delta_post_tau',
#		'mu_alpha',
#		'mu_nu',
#		'mu_tau',
		'mean_alpha',
		'mean_nu',
		'mean_tau'
		)
  nodes_dim <- NA
	for(nd in 1:length(all_nodes)){
		if(length(dim(nds[[all_nodes[nd]]]))==1){nodes_dim[nd] <- 1}
		if(length(dim(nds[[all_nodes[nd]]]))==2){nodes_dim[nd] <- dim(nds[[all_nodes[[nd]]]])[2]}
	}
	subarray <- array(dim=c(sum(nodes_dim), # Length full param space
		dim(nds[[1]])[1],                     # Number of samples
		length(shards)                        # Number of shards
	))
	rm(nds) # To avoid errors (nds previously used for names and dimensions, not mcmc samples)
	detailed_name <- NA
	for(sh in 1:length(shards)){
		cntr <- 0
		for(node_name in all_nodes){
			# Additional iteration for high dim nodes
		  for(dm in 1:dim(as.matrix(shards[[sh]]$nds[[node_name]]))[2]){ # Only for nodes with up to one hiearchical unit dimension
				cntr <- cntr+1
				subarray[cntr,,sh] <- as.matrix(shards[[sh]]$nds[[node_name]])[,dm]
				detailed_name[cntr] <- paste(node_name,dm,sep='')
			}
		}
	}
	CMC <- consensusMCindep(subarray)
	#CMC <- consensusMCcov(subarray)
	rownames(CMC) <- detailed_name
	return(list(CMC=CMC))
}
batches$recombination$cmc <- recombine_ezddm(batches)
save(batches,file='bayes_ezddm_onlydrift_divided.RData')

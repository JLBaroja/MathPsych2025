library('parallelMCMCcombine')
consensus_recombine <- function(shards,node_name){
	#node_name <- 'mean_alpha'
	subarray <- array(dim=c(1,length(shards[[1]]$nds[[node_name]]),length(shards)))
	for(sh in 1:length(shards)){
		subarray[1,,sh] <- shards[[sh]]$nds[[node_name]]
	}
	CMC <- consensusMCindep(subarray)
	return(list(CMC=CMC))
#	SDE <- semiparamDPE(subarray)
#	return(list(CMC=CMC,SDE=SDE))
}

recombine_joint <- function(shards,node_names){
	# Kinda redundant, but better to keep this and the previous
	# function separated for now
	#node_name <- 'mean_alpha'
	subarray <- array(dim=c(length(node_names), # Length param space
		length(shards[[1]]$nds[[1]])[1],          # Number of samples
		length(shards)))                          # Number of shards
	for(sh in 1:length(shards)){
		cntr <- 0
		for(node_name in node_names){
			cntr <- cntr+1
			subarray[cntr,,sh] <- shards[[sh]]$nds[[node_name]]
		}
	}
	CMC <- consensusMCcov(subarray)
	rownames(CMC) <- node_names
	return(list(CMC=CMC))
#	SDE <- semiparamDPE(subarray)
#	return(list(CMC=CMC,SDE=SDE))
}

recombine_full_space <- function(shards){
	#shards <- shardings$shards_homogeneous$shards
	nds <- shards[[1]]$nds
	#print(names(nds))
	all_nodes <- names(nds)[names(nds)!='lp__']
#	all_nodes <- c(
#		'delta_prior_alpha',
#		'delta_prior_nu',
#		'delta_prior_tau',
#		'delta_post_alpha',
#		'delta_post_nu',
#		'delta_post_tau',
#		'mu_alpha',
#		'mu_nu',
#		'mu_tau',
#		'mean_alpha',
#		'mean_nu',
#		'mean_tau'
#		)
	nodes_dim <- NA
	for(nd in 1:length(all_nodes)){
		if(length(dim(nds[[all_nodes[nd]]]))==1){nodes_dim[nd] <- 1}
		if(length(dim(nds[[all_nodes[nd]]]))==2){nodes_dim[nd] <- dim(nds[[nd]])[2]}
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
	CMC <- consensusMCcov(subarray)
	rownames(CMC) <- detailed_name
	return(list(CMC=CMC))
}

recombine_ezddm <- function(shards){
	#shards <- shardings$shards_homogeneous$shards
	nds <- shards[[1]]$nds
	#print(names(nds))
	all_nodes <- names(nds)[names(nds)!='lp__']
	nodes_dim <- NA
	for(nd in 1:length(all_nodes)){
		if(length(dim(nds[[all_nodes[nd]]]))==1){
			nodes_dim[nd] <- 1
		}
#		if(length(dim(nds[[all_nodes[nd]]]))==2){nodes_dim[nd] <- dim(nds[[nd]])[2]}
		if(length(dim(nds[[all_nodes[nd]]]))>1){
			nodes_dim[nd] <- prod(dim(nds[[nd]])[c(2:length(dim(nds[[nd]])))])
		}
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
			nody <- shards[[sh]]$nds[[node_name]]
		  for(dm in 1:dim(as.matrix(shards[[sh]]$nds[[node_name]]))[2]){ # Only for nodes with up to one hiearchical unit dimension
				cntr <- cntr+1
				subarray[cntr,,sh] <- as.matrix(shards[[sh]]$nds[[node_name]])[,dm]
				detailed_name[cntr] <- paste(node_name,dm,sep='')
			}
		}
	}
	CMC <- consensusMCcov(subarray)
	rownames(CMC) <- detailed_name
	return(list(CMC=CMC))
}

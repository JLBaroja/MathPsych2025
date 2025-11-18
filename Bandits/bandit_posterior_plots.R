posterior <- extract(fit)
alpha_post <- posterior$alpha
beta_post <- posterior$beta

try(dev.off())
layout(matrix(1:3,ncol=3))
plot(NULL,xlim=c(0,1),ylim=c(0,5))
for(d in 1:dim(alpha_post)[2]){
	ht <- hist(alpha_post[,d],breaks=100,plot=F)
	lines(ht$mids,ht$dens)
}
plot(NULL,xlim=c(0,10),ylim=c(0,2))
for(d in 1:dim(beta_post)[2]){
	ht <- hist(beta_post[,d],breaks=100,plot=F)
	lines(ht$mids,ht$dens)
}
plot(alpha_post,beta_post)

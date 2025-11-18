rm(list=ls())
library('rstan')
load('bayes_ezddm_full.RData')
nds_F <- extract(fit)
load('bayes_ezddm_divided.RData')
cmc_D <- batches$recombination$cmc[[1]]

plot_node <- function(name,add_cmc=F,xlimz=c(0,4)){
	arr <- nds_F[[name]]
	means <- nds_F[[paste('mean_',name,sep='')]]
	delta_post <- nds_F[[paste('delta_post_',name,sep='')]]
	delta_prior <- nds_F[[paste('delta_prior_',name,sep='')]]
# EZ-DDM parameter
	colors <- c('#ed820a','#2784d6')
	#plot(NULL,xlim=c(min(arr),max(arr)),ylim=c(0,2))
	if(name=='alpha'){
		label_left <- expression(mu[alpha])
		label_right <- expression(delta[alpha])
	}
	if(name=='nu'){
		label_left <- expression(mu[nu])
		label_right <- expression(delta[nu])
	}
	if(name=='tau'){
		label_left <- expression(mu[tau])
		label_right <- expression(delta[tau])
	}
	plot(NULL,xlim=xlimz,ylim=c(0,2.75),axes=F,ann=F)
	mtext(label_left,1,line=1.5,cex=1.2)
	mtext('Individual Parameters and Hierarchical Means',3,line=0.25,cex=0.75)
	axis(1)
	for(cn in 1:2){
		for(s in 1:9){
			dens <- density(arr[,s,cn],from=xlimz[1],to=xlimz[2])
			lines(dens,col=paste(colors[cn],'77',sep=''),lwd=0.5)
		}
		dens <- density(means[,cn],from=xlimz[1],to=xlimz[2])
		#lines(dens,col='#000000',lwd=4)
		lines(dens,col=colors[cn],lwd=3)
	}
	if(add_cmc){
			polygon(x=c(-6,6,6,-6),y=c(-1,-1,10,10),col='#ffffff88',border=F)
		for(cn in 1:2){
			cmc_mean <- cmc_D[paste('mean_',name,cn,sep=''),]		
			dens <- density(cmc_mean,from=xlimz[1],to=xlimz[2],n=1001)
			#lines(dens,col='#333333',lwd=4)
			lines(dens,col=colors[cn],lwd=3,lty='21')
		}
	}
	legend(xlimz[2],2.75,legend=c('Convex change','Concave change'),col=colors,
		lwd=3,xjust=1,seg.len=.75,x.intersp=0.5,cex=0.8,box.lty='blank')	
	box()

# Hyper Delta
	plot(NULL,xlim=c(-2.5,2.5),ylim=c(0,2),axes=F,ann=F)
	mtext(label_right,1,line=1.5,cex=1.2)
	mtext('Difference between Hierarchical Means',3,line=0.25,cex=0.75)
	axis(1)
	abline(v=0,lty='dashed')
	dens_post <- density(delta_post,from=-2.5,to=2.5,n=1001)
	dens_prior <- density(delta_prior,from=-2.5,to=2.5,n=1001)
	sup <- seq(-2.5,2.5,length.out=1001)
	col_post <- '#0ba47e'
	col_prior <- '#88e99a'
	lines(dens_post,col=col_post,lwd=3)
	lines(dens_prior,col=col_prior,lwd=3)
	#lines(sup,dnorm(sup))
	lines(rep(0,2),
		c(dens_post$y[dens_post$x==0],dens_prior$y[dens_prior$x==0]),
		type='o',pch=21,cex=1.25,
		bg=c('#000000','#ffffff'),lwd=1.5)
	if(add_cmc){
		polygon(x=c(-6,6,6,-6),y=c(-1,-1,10,10),col='#ffffff88',border=F)
		cmc_delta_prior <- cmc_D[paste('delta_prior_',name,'1',sep=''),]		
		cmc_delta_post <- cmc_D[paste('delta_post_',name,'1',sep=''),]	
		dens_post <- density(cmc_delta_post,from=-2.5,to=2.5,n=1001)
		dens_prior <- density(cmc_delta_prior,from=-2.5,to=2.5,n=1001)
		lines(dens_post,col=col_post,lwd=3,lty='21')
		lines(dens_prior,col=col_prior,lwd=3,lty='21')
	lines(rep(0,2),
		c(dens_post$y[dens_post$x==0],dens_prior$y[dens_prior$x==0]),
		type='o',pch=21,cex=1.25,lty='21',
		bg=c('#000000','#ffffff'),lwd=1.5)
	}
	legend(2.5,2,legend=c('Prior','Posterior'),col=c(col_prior,col_post),
		lwd=3,xjust=1,seg.len=.75,x.intersp=0.5,cex=0.8,box.lty='blank')
	box()
}

if(F){
try(dev.off())
x11(w=8,h=16)
layout(matrix(1:6,ncol=2,byrow=T))
plot_node('alpha')
plot_node('nu',xlimz=c(-2,2))
plot_node('tau')
}

make_pdf <- function(node,cmc=F,filename,...){
	pdf(file=filename,width=6,height=3)
	par(mar=rep(1,4),mgp=c(3,.25,0),tck=-0.02,oma=c(1.5,0,.5,0))
	layout(matrix(1:2,ncol=2))
	plot_node(node,add_cmc=cmc,...)
	dev.off()
}

make_pdf('alpha',cmc=F,'ez_alpha_full.pdf')
make_pdf('alpha',cmc=T,'ez_alpha_div.pdf')
make_pdf('nu',xlimz=c(-2,2),cmc=F,'ez_nu_full.pdf')
make_pdf('nu',xlimz=c(-2,2),cmc=T,'ez_nu_div.pdf')
make_pdf('tau',cmc=F,'ez_tau_full.pdf')
make_pdf('tau',cmc=T,'ez_tau_div.pdf')


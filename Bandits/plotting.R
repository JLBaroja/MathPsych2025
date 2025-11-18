load('bayes_bandit_full.RData')
load('true_simul.RData')
fit <- extract(fit)
n_part <- dim(fit$alpha)[2]
load('bayes_bandit_divided.RData')
cols_s <- c('#e41a1c','#377eb8','#4daf4a','#984ea3','#ff7f00','#ffff33','#a65628','#f781bf','#999999')
cols_s <- c(
  "#E6194B",  # Vivid red
  "#3CB44B",  # Vivid green
  "#4363D8",  # Vivid blue
  "#F58231",  # Strong orange
  "#911EB4",  # Intense purple
  "#46F0F0",  # Bright cyan
  "#F032E6",  # Vivid magenta
  "#BCF60C",  # Electric lime
  "#FFD700"   # Bright yellow
)
cols_s <- c(
  "#E6194B",  # Vivid red
  "#3CB44B",  # Vivid green
  "#4363D8",  # Vivid blue
  "#EEC710",  # Strong orange
  "#911EB4",  # Intense purple
  "#46F0F0",  # Bright cyan
  "#F032E6",  # Vivid magenta
  "#BCF60C",  # Electric lime
  "#FF8800"   # Deep orange (replaces yellow)
)

# Plotting
single_contour <- function(xplt,yplt,...){
	ellipse <- MASS::kde2d(xplt,yplt,n=50)
	contour(ellipse,levels=max(ellipse$z)*.3,drawlabels=F,add=T,...)
}

plot_bandit_joint <- function(recombined=F,subposteriors=NULL,ylimz=c(0,12),
															title=NULL){
	cmc <- batches$recombination$cmc$CMC
	if(!is.null(subposteriors)){parts <- subposteriors}
		 else{parts <- 1:n_part}
	plot(NULL,xlim=c(0,1),ylim=ylimz,axes=F,ann=F)
	axis(1)
	axis(2,padj=0.5,cex.axis=1.5);box()
	for(i in parts){
		points(true_param$t_alpha[i],true_param$t_beta[i],
					 col=paste(cols_s[i],'dd',sep=''),
					 pch=4,cex=1,lwd=1.5)
			xp <- fit$alpha[,i]
			yp <- fit$beta[,i]
			single_contour(xp,yp,lwd=3.5,col=cols_s[i])
	}
	if(recombined){
		for(i in parts){
			# Plot recombined solution
			xp <- cmc[paste('alpha',i,sep=''),]
			yp <- cmc[paste('beta',i,sep=''),]
			single_contour(xp,yp,lwd=4,col=cols_s[i],lty='11')
		}
	}
	if(!is.null(subposteriors)){
		for(b in 1:(length(batches)-1)){
			for(i in subposteriors){
			xp <- cmc[paste('alpha',i,sep=''),]
			yp <- cmc[paste('beta',i,sep=''),]
			single_contour(xp,yp,lwd=3,col=cols_s[i],lty='11')
				xp <- batches[[b]]$nds$alpha[,i]
				yp <- batches[[b]]$nds$beta[,i]
				single_contour(xp,yp,lwd=2,col=cols_s[i],lty='33')
			}
		}
	}
	legend('topright',
				 #,xjust=0,yjust=0,
				 seg.len=1.1,cex=0.8,
		legend=c('Full-data posterior','Recombined posterior','Subposteriors'),
		col=c('black'),lwd=c(2.5,3,1),lty=c('solid','11','22'))
	mtext(expression(alpha),1,cex=1.75,line=2)
	mtext(expression(beta),2,cex=1.75,line=1.75)
	mtext(title,3,line=0.5,cex=1.5)
}

pdf(file='bandit_recovery_1.pdf',width=6,height=6)
par(mgp=c(3,0.75,0),cex.axis=1.5,mar=c(3.5,3.5,2,2),tck=-0.01)
plot_bandit_joint(title='Full-Data Posterior')
dev.off()

pdf(file='bandit_recovery_2.pdf',width=6,height=6)
par(mgp=c(3,0.75,0),cex.axis=1.5,mar=c(3.5,3.5,2,2),tck=-0.01)
plot_bandit_joint(recombined=T,title='Recombined Posterior')
dev.off()

pdf(file='bandit_recovery_3.pdf',width=6,height=6)
par(mgp=c(3,0.75,0),cex.axis=1.5,mar=c(3.5,3.5,2,2),tck=-0.01)
plot_bandit_joint(subposteriors=c(1,2,7,9),title='Selected Subposteriors')
dev.off()

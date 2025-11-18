rm(list=ls())
vpw <- read.csv('vpw08.csv')
A <- as.numeric(!vpw$noChange)
B <- as.numeric(!vpw$qualitative)
C <- as.numeric(vpw$concave)
cond1 <- vpw[which(A==1&B==1&C==0),]
cond2 <- vpw[which(A==1&B==1&C==1),]
cond1$conds <- 1;cond2$conds <- 2
yo <- rbind(cond1,cond2)
yo$rt <- yo$RT
yo$subjs <- yo$pnum
yo$choice <- yo$accuracy
write.csv(yo,file='vpw_formatted.csv',row.names=F)


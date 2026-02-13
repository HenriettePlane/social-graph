# this function calcualates the publications in subsequent periods
# split out by the value of some variable
varEffect <- function(df, df$var){
	iter <- sort(unique(df$var))
	n <- NULL
	p1 <- NULL
	p2 <- NULL
	p3 <- NULL
	p4 <- NULL
	p5 <- NULL
	p6 <- NULL
	p7 <- NULL
	p8 <- NULL
	p9 <- NULL
	AllPubs <- data.frame(n, p1, p2, p3, p4, p5, p6, p7, p8, p9) 
	for (i in 1:length(iter)){
		sub <- df[which(df$var == iter[i]),]
		n <- nrow(sub)
		p1 <- mean(sub$t1)
		p2 <- mean(sub$t2)
		p3 <- mean(sub$t3)
		p4 <- mean(sub$t4)
		p5 <- mean(sub$t5)
		p6 <- mean(sub$t6)
		p7 <- mean(sub$t7)
		p8 <- mean(sub$t8)
		p9 <- mean(sub$t9)
		pubs <- data.frame(n, p1, p2, p3, p4, p5, p6, p7, p8, p9)
		AllPubs <- rbind(AllPubs, pubs)
	}
	return (AllPubs)
}
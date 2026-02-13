# this function calculates the publications for authors 
# who start in different periods to check the effect of 
# starting date.

periodEffect <- function(df){
	periods <- sort(unique(df$newDate)) # only works if this variable is present
	newDate <- NULL
	p1 <- NULL
	p2 <- NULL
	p3 <- NULL
	p4 <- NULL
	p5 <- NULL
	p6 <- NULL
	p7 <- NULL
	p8 <- NULL
	p9 <- NULL
	periodPubs <- data.frame(newDate, p1, p2, p3, p4, p5, p6, p7, p8, p9) 
	for (i in 1:length(periods)){
		sub <- df[which(df$newDate == periods[i]),]
		newDate <- periods[i]
		p1 <- mean(sub$t1)
		p2 <- mean(sub$t2)
		p3 <- mean(sub$t3)
		p4 <- mean(sub$t4)
		p5 <- mean(sub$t5)
		p6 <- mean(sub$t6)
		p7 <- mean(sub$t7)
		p8 <- mean(sub$t8)
		p9 <- mean(sub$t9)
		pubs <- data.frame(newDate, p1, p2, p3, p4, p5, p6, p7, p8, p9)
		periodPubs <- rbind(periodPubs, pubs)
	}
	return (periodPubs)
}
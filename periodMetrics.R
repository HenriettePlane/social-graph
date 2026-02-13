# this function sticks a period behind my graph metrics in my sorted
# local_metrics data frame

periodMetrics <- function(prep){
	period <- c("t0","t1", "t2", "t3", "t4", "t5", "t6", "t7", "t8")
	bob1000 <- prep[which(prep$authid == 1000),]
	bob1000 <- bob1000[1:9,]
	periodMetrics <- cbind(bob1000, period)
	authorList <- unique(prep$authid)
	for (i in 1:length(unique(prep$authid))){
		bob <- prep[which(prep$authid == authorList[i]),]
		if (nrow(bob) >= 9){
			bob <- bob[order(bob$date2),]
			bob <- bob[1:9,] # this selects the first 9 rows
			bob <- cbind(bob, period)
			periodMetrics <- rbind(periodMetrics, bob)
		}
	}
	return (unique(periodMetrics))
}
# this file contains my attempt to create a graph that is new for e
# every new entry in the dataset.

auth <- subset(aip, select=c("authid", "idfile", "date2"))

dates <- sort(unique(aip$date2))

for (i in 2:9){
	
	day1 <- dates[(i-1)]
	day2 <- dates[i]
	gnames <- list("g0", "g1", "g2", "g3", "g4", "g5", "g6", "g7", "g8", "g9")

	## Subsetting the date to the right period.
	subset1 <- subset(auth, day1 <= date2)
	period_set <- subset(subset1, date2 <= day2, select=c(authid, idfile))

	## Building a Graph ##
	# this builds a graph by assuming coauthorship on a draft is a network tie
	# There graph will be undirected and there are no loops
	df_period <- data.frame(period_set$authid, period_set$idfile)
	M <- as.matrix(table(df_period))
	Mrow <- M %*% t(M)
	gnames[i] <- graph.adjacency(Mrow, weighted=NULL, mode="undirected", diag=FALSE)


}


# datesv <- sort(unique(visible$date2))

### from here on out we'll want to run it ###
vdegree <- NULL
vconstraint <- NULL
vcentrality <- NULL
authid <- NULL
date2 <- NULL
local_metrics_v <- data.frame(vdegree, vconstraint, vcentrality, authid, date2)


# This is the for loop that extracts and calculates the data for each period
for (i in 10:34){
	
	day1 <- datesv[(i-9)]
	day2 <- datesv[i]

	## Subsetting the date to the right period.
	subset1 <- subset(visible, day1 <= date2)
	period_set <- subset(subset1, date2 <= day2, select=c(authid, rfc))

	## Building a Graph ##
	# this builds a graph by assuming coauthorship on a draft is a network tie
	# There graph will be undirected and there are no loops
	df_period <- data.frame(period_set$authid, period_set$rfc)
	M <- as.matrix(table(df_period))
	Mrow <- M %*% t(M)
	g <- graph.adjacency(Mrow, weighted=NULL, mode="undirected", diag=FALSE)

	## Local Metrics ##
	# this block sets the local metrics of the 
	# vertices as vertex attributes
	V(g)$vdegree <- degree(g)
	V(g)$vconstraint <- constraint(g)
	V(g)$vcentrality <- betweenness(g)
	V(g)$authid <- V(g)$name
	V(g)$date2 <- toString(day2)

	# this returns vertex attributes as a data frame
	local_metrics2 <- as.data.frame(vertex.attributes(g))
	local_metrics_v <- rbind(local_metrics_v, local_metrics2)


}
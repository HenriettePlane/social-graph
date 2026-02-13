# this file shows how I calculated the metrics on the visible network

# this builds the dataframe I append my results to
idegree <- NULL
iconstraint <- NULL
icentrality <- NULL
authid <- NULL
date2 <- NULL
local_metrics_i <- data.frame(idegree, iconstraint, icentrality, authid, date2)

# This selects the part of the dataset that forms the visible network
listed <- aip[which(aip$etal.x == 1 & aip$unlisted == 0),]
no_etal <- aip[which(aip$etal ==0),]
visible <- rbind(listed, no_etal)

# the lsit of periods to iterate over
datesi <- sort(unique(visible$date2))

# This is the for loop that extracts and calculates the local metrics
# for each period
for (i in 10:35){
	
	day1 <- datesi[1]
	day2 <- datesi[i]

	## Subsetting the date to the right period.
	subset1 <- subset(visible, day1 <= date2)
	period_set <- subset(subset1, date2 <= day2, select=c(authid, idfile))

	## Building a Graph ##
	# this builds a graph by assuming coauthorship on a draft is a network tie
	# There graph will be undirected and there are no loops
	df_period <- data.frame(period_set$authid, period_set$idfile)
	M <- as.matrix(table(df_period))
	Mrow <- M %*% t(M)
	g <- graph.adjacency(Mrow, weighted=NULL, mode="undirected", diag=FALSE)

	## Local Metrics ##
	# this block sets the local metrics of the 
	# vertices as vertex attributes
	V(g)$idegree <- degree(g)
	V(g)$iconstraint <- constraint(g)
	V(g)$icentrality <- betweenness(g)
	V(g)$authid <- V(g)$name
	V(g)$date2 <- toString(day2)

	# this returns vertex attributes as a data frame
	local_metrics2 <- as.data.frame(vertex.attributes(g))
	local_metrics_i <- rbind(local_metrics_i, local_metrics2)


}
# path = Documents/Innovation/Data/for_loop.R
# This is my script to extract the relevant metrics of the people in 
# the network and create a dataset that can be merged back in.

### This part can be commented out when repeating the script ###

# This imports the dataset and libraries we need.
library(foreign)
# authors <- read.dta("Documents/Innovation/Data/idauth_5.dta")
library(igraph)


# # This builds the dataframe on which we append the calculated values.
degree <- NULL
constraint <- NULL
centrality <- NULL
authid <- NULL
date2 <- NULL
local_metrics <- data.frame(degree, constraint, centrality, authid, date2)


# This gets the list of dates to iterate over
dates <- sort(unique(auth$date2))

### from here on out we'll want to run it ###

# This is the for loop that extracts and calculates the data for each period
for (i in 31:35){
	
	day1 <- dates[i-9]
	day2 <- dates[i]

	## Subsetting the date to the right period.
	subset1 <- subset(auth, day1 <= date2)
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
	E(g)$weight <- (1 / count.multiple(g))
	g <- simplify(g)
	V(g)$degree <- degree(g)
	V(g)$constraint <- constraint(g)
	V(g)$centrality <- betweenness(g)
	V(g)$authid <- V(g)$name
	V(g)$date2 <- toString(day2)

	# this returns vertex attributes as a data frame
	local_metrics2 <- as.data.frame(vertex.attributes(g))
	local_metrics <- rbind(local_metrics, local_metrics2)


}
	





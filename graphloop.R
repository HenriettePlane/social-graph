# Author: Jet van Genuchten
# email: jetvangenuchten@gmail.com

# The purpose of this file is to extract a list of weighted graphs from
# a dataset that can be reused to calculate the different metrics I am 
# interested in.

### This imports the datasets and libraries we need to start the analysis ###
library(foreign)
auth <- read.dta("idauth_5.dta")
library(igraph)

### Here the actual graph building starts ###
# This gets the list of dates to iterate over
dates <- sort(unique(auth$date2))

# this creates the list we're going to store our graphs in
graphList <- list()
# This is the for loop that extracts and calculates the data for each period
# I ran it twice, the first 9 periods build up to a network, so there
# the for loop is "for (i in 1:9){ day1 <- dates[1] day2 <- dates[i]"
for (i in 10:35){
	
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

	## Key metrics for merging ##
	V(g)$authid <- V(g)$name
	V(g)$date2 <- toString(day2)
	V(g)$unwDegree <- degree(g)
	V(g)$unwConstraint <- constraint(g)
	V(g)$unwCentrality <- betweenness(g)
	## turns the graph into a simple graph ##
	E(g)$weight <- 1 / count.multiple(g)
	g <- simplify(g, edge.attr.comb = "min")
	g$day1 <- day1
	g$day2 <- day2

	V(g)$degree <- degree(g)
	V(g)$constraint <- constraint(g)
	V(g)$centrality <- betweenness(g)
	graphList[[length(graphList)+1]] <- g

}

### merging my local metrics into my dataset ###
authors <- merge(authors, local_metrics, 
	(by= c("authid", "date2"), all.authors = TRUE)

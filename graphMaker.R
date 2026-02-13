# This file contains functions to build different types of
# graphs
library("igraph")

# this filters out "invisible" authors to
# create a graph of the visible network
selectVisible <- function(df){
	return(df[which(df$unlisted == 0),])
}

# This function takes a data frame and builds a graph
# based on a vars which should be in the form of c("nodes", "edges", "period")
graphMaker <- function(df, vars){	
	df <- df[vars]
	df <- unique(df)
	M <- as.matrix(table(df))
	Mrow <- M %*% t(M)
	g <- graph.adjacency(Mrow, weighted=NULL, mode="undirected", diag=FALSE)
	return(g)
}

# a function that takes in a df and makes a list of graphs 
# from the dataset between the periods start and
# end over a span of "span" periods
graphMethod <- function(auth, a, b, span){
	gL <- list()
	dates <- sort(unique(auth$date2))
	for (i in a:b){
		if ((i - span) < 1){
			day1 <- dates[1]
		} else {
		day1 <- dates[i-span]
		}
		day2 <- dates[i]

		## Subsetting the date to the right period.
		subset1 <- subset(auth, day1 <= date2)
		period_set <- subset(subset1, date2 <= day2)

		g <- graphMaker(period_set, c("authid", "idfile"))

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
		V(g)$centrality <- betweenness(g) # this uses unweighed edges
		gL[[length(gL)+1]] <- g
	}
	return(gL)
}

metricsExtract <- function(gl){
	local_metrics <- as.data.frame(vertex.attributes(gl[[1]]))
	for (i in 2:length(gl)){
		g <- gl[[i]]
		lm <- as.data.frame(vertex.attributes(g))
		local_metrics <- rbind(local_metrics, lm)
	}
	return(local_metrics)
}

gRemove <- function(){
	return ("rm(graphMethod, selectVisible, graphMaker, 
		metricsExtract, gRemove)")
}

# all the stuff together

# this imports the libraries and the dataset we need
library(foreign)
auth <- read.dta("Documents/Innovation/Data/idauth_5.dta")
library(igraph)

## Building a Graph ##
# this builds a graph by assuming coauthorship on a draft is a network tie
period_set <- subset(auth, date2 < "1994-07-30", select=c(authid, idfile))
df_period <- data.frame(period_set$authid, period_set$idfile)
M <- as.matrix(table(df_period))
Mrow <- M %*% t(M)
g <- graph.adjacency(Mrow, weighted=NULL, mode="undirected", diag=FALSE)


## Global metrics ##
# this block calculates some possibly interesting global metrics
# clusters <- clusters(g, mode="strong")
# diameter <- diameter(g)
# vertices <- length(unique(period_set$authid))
# date2 <- "1994-01-01"
# # this list contains the calculated objects
# period2 <- list(clusters, diameter, vertices)
# global_metrics <- list(period, ...)


## Local Metrics ##
# this block sets the local metrics of the 
# vertices as vertex attributes
V(g)$degree <- degree(g)
V(g)$constraint <- constraint(g)
V(g)$centrality <- betweenness(g)
V(g)$authid <- V(g)$name
V(g)$date2 <- "1994-07-29"

# this returns vertex attributes as a data frame
local_metrics2 <- as.data.frame(vertex.attributes(g))
local_metrics <- rbind(local_metrics, local_metrics2)


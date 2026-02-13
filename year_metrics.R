# this script should iterate over each period, calculate global
# and local metrics and put the calculated values in a data frame
# that can be merged with our original data.

# this should be replaced by an iterator so I don't have to push a button
date <- "1994-04-01"
period_set <- subset(auth, date2 < "1994-04-02", select=c(authid, idfile))

period <- date # period key, untill but not including this date

# this block reshapes the data into a graph
df_period <- data.frame(period_set$authid, period_set$idfile)
M <- as.matrix(table(df_period))
Mrow <- M %*% t(M)
g <- graph.adjacency(Mrow, weighted=NULL, mode="undirected", diag=FALSE)

# calculating global metrics
cl <- clusters(g, mode="strong") # global metric, connected components
clusters_n <- cl$no # number of clusters, to summerize the data
# max_cluster <- max(unique(cl))
diameter <- diameter(g)
degree <- degree(g) # this returns in local metrics, so don't do double work
max_degree <- max(degree(g))
vertices <- length(unique(period_set$authid))

# adding them to the data frame
g_metrics_period <- data.frame(period, clusters_n, diameter, vertices, max_degree)

global_metrics2 <- g_metrics_period


# clusters

# global_metrics2 <- rbind(global_metrics2, g_metrics_period)

# global_metrics2


# calculating local metrics and adding them ot a data frame

authid <- as.data.frame(vertex.attributes(g))
degree <- as.data.frame(degree(g))
centrality <- as.data.frame(betweenness(g))
# pagerank <- as.data.frame(page.rank(g))
constraint <- as.data.frame(constraint(g))



l_metrics_period <- as.data.frame(vertex.attributes(g), betweenness(g), constraint(g))

# attach(l_metrics_period)
# l_metrics_period$period <- period
# detach(l_metrics_period)

# local_metrics <- rbind(local_metrics, l_metrics_period)

# global_metrics2


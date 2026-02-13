# path = Documents/Innovation/Data/make_graph.R
# this file is just the code to turn my dataset into a graph



period_set <- subset(auth, date2 < "1994-04-02", select=c(authid, idfile))
df_period <- data.frame(period_set$authid, period_set$idfile)
M <- as.matrix(table(df_period))
Mrow <- M %*% t(M)
g <- graph.adjacency(Mrow, weighted=NULL, mode="undirected", diag=FALSE)


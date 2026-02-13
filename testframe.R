df_test <- data.frame( person = c('Sam','Sam','Sam','Greg','Tom','Tom','Tom','Mary','Mary'), 
	group = c('a','b','c','a','b','c','d','b','d'), stringsAsFactors = F)
M <- as.matrix(table(df_test))
Mrow <- M %*% t(M)
g <- graph.adjacency(Mrow, weighted=NULL, mode="undirected", diag=FALSE)

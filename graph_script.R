# this program is written to read a stata file,
# extract a graph,
# calculate a number of metrics on that graph
# store them in a way that I can refer back to them

# this loads the dataset and shows the variables present
library(foreign)
auth <- read.dta("Documents/Innovation/Data/idauth_5.dta")
names(auth)

#this shows the periods for which we'll make seperate graphs
sort(unique(auth$date2))

# this selects a subset based on a period. 
# Rebuild to iterate by itself. Series and Authid are 
# the buildingstones for my graph
period <- subset(auth, date2 < "1997-04-11", 
	select=c(authid, series))


# these commands reshape the affiliation subset to a weighted,
# undirected graph. The weight equals the amount of drafts two
# authors collaborated on
library(igraph)
df_period <- data.frame(period$authid, period$series)
M <- as.matrix(table(df_period))
Mrow <- M %*% t(M)
g <- graph.adjacency(Mrow, weighted=NULL, mode="upper")

# Global Graph metrics, to calculate per period
year <- 
cl <- clusters(g, mode="strong") #connected components
clusters <- cl$no
diameter <- diameter(g)
max_degree <- max(degree(g))
nodes <- length(unique(period$authid))


# Constructing a data frame to hold info per period
# metrics <- list(year="", nodes="", clusters=cl, diameter="", degree="")
metrics_y <- data.frame(year, clusters, diameter, nodes, max_degree)
# names(metrics) <- ("year", "clusters", "diameter", "nodes", "max_degree")
# global_metrics <- list(metrics_94, metrics_95,...)
global_metrics <- rbind(metrics_y, metrics_z)




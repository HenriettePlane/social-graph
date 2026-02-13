# path = Documents/Innovation/Data/local_metrics.R

# this block sets the local metrics of the 
# vertices as vertex attributes

V(g)$degree <- degree(g)
V(g)$constraint <- constraint(g)
V(g)$centrality <- betweenness(g)
V(g)$authid <- V(g)$name
V(g)$date2 <- "1994-04-01"

# this returns the dataframe that can be merged back to the dataset

local_metrics1 <- as.data.frame(vertex.attributes(g))






#local_metrics <- rbind(local_metrics1, local_metrics2)

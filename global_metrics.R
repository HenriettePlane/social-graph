# this file contains the global metrics

clusters <- clusters(g, mode="strong")
diameter <- diameter(g)
vertices <- length(unique(period_set$authid))
period <- 

# adding them to the data frame
period2 <- list(clusters, diameter, vertices)

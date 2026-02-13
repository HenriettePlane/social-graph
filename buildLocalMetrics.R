# This file contains my function
# for building local metrics

build <- function(graphList){
	g <- graphList[[1]]
	V(g)$eccentricity <- eccentricity(g)
	local_metrics <- as.data.frame(vertex.attributes(g))
	for (i in 2:26){
		g <- graphList[[i]]
		V(g)$eccentricity <- eccentricity(g)
		lm <- as.data.frame(vertex.attributes(g))
		local_metrics <- rbind(local_metrics, lm)
	}
 	return (local_metrics)
}

lm <- build(graphList)
vlm <- build(visGraphList)
lm <- lm[c(2:3,7:10)]
vlm <- vlm[c(2:3,7,9)]
library(reshape)
vlm <- rename(vlm, c(degree="vDegree", centrality="vCentrality"))
lm <- merge(lm, vlm, by=c("authid","date2"), all.x = TRUE)
rm(vlm)
rm(build)

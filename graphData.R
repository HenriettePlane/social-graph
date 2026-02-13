# this file contains a function to extract
# global information about my graphs

gData <- function(graphList){
	ncl <- NULL
	maxcl <- NULL
	date1 <- NULL
	date2 <- NULL
	gdata <- data.frame(ncl, maxcl, date1, date2)
	for (i in 1:length(graphList)){
		g <- graphList[[i]]
		cl <- clusters(g)
		ncl <- cl$no
		maxcl <- max(cl$csize)
		date1 <- g$day1
		date2 <- g$day2
		gd <- data.frame(ncl, maxcl, date1, date2)
		gdata <- rbind(gdata, gd)
	}
	return(gdata)
}
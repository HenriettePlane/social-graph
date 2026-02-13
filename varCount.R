## this is my attempt to make a more modular function than
# the one above, aimed at adding just one count variable
# I think this is similar to what the plyr package does ()


bobAdder <- function(bob, dates){
	bob <- bob[order(bob$date2),]
	newDate <- min(unique(bob$date2))
	i <- match(newDate, dates)
	date2 <- dates[i:(i+8)]
	period <- c(1:9)
	addBob <- data.frame(date2, period)
	addBob$authid <- unique(bob$authid)
	return(addBob)
}

addVarCount <- function(df){
	aList <- unique(df$authid)
	dates <- sort(unique(df$date2))
	total <- bobAdder(df[which(df$authid == aList[1]), ], dates)
	for (i in 2:length(aList)){
		a <- bobAdder(df[which(df$authid == aList[i]), ], dates)
		total <- rbind(total, a)
	}
	return(total)
}



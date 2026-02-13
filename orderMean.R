orderMean <- function(df, date){
	return(mean(df$order))
}

# this function takes in an input data frame containting information
# about one author, applies a function and returns a different data
# frame containing an calcualtion of a certaint value for each period
bobMaker <- function(bob, dates){
	bob <- bob[order(bob$date2),]
	newDate <- min(unique(bob$date2))
	i <- match(newDate, dates)
	date2 <- dates[i:(i+8)]
	order <- c()
	for (index in 1:9){
		order[length(order)+1] <- orderMean(bob, date2[index])
	}
	bobCount <- data.frame(date2, order)
	bobCount$authid <- unique(bob$authid)
	return(bobCount)
}

totalCounter <- function(df){
	aList <- unique(df$authid)
	dates <- sort(unique(df$date2))
	total <- bobMaker(df[which(df$authid == aList[1]), ], dates)
	for (i in 2:length(aList)){
		a <- bobMaker(df[which(df$authid == aList[i]), ], dates)
		total <- rbind(total, a)
	}
	return(total)
}
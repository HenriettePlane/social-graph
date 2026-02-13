# this file contains fucntions to 
# count series and add them to each period 
# that an actor is in the network

# this function counts the number of a unique series in
# a certaint period and returns that count
seriesCount <- function(df){
	return (length(unique(df$series)))
}

# counts unique rfc's
rfcCount <- function(df){
	return (length(unique(df$rfc)))
}

# counts number of working groups an author has worked with
wgCount <- function(df){
	return (length(unique(df$wg)))
}

orderFinder <- function(df){
	if(length(unique(df$order)) == 1){
		return(unique(df$order))
	} 
	return("mix")
}

treatmentFinder <- function(df){
	if (sum(df$etal) == 0 && sum(df$unlisted) == 0){
		return("no_etal")
	} else if (sum(df$etal) == nrow(df)){
		if (sum(df$unlisted) == 0){
			return("etal")
		} else if (sum(df$unlisted) == nrow(df)){
			return("unlisted")
		} 
	}
	return("mix")
}




# this function takes in an input data frame containting information
# about one author, applies a function and returns a different data
# frame containing an calcualtion of a certaint value for each period
bobMaker <- function(bob, dates){
	bob <- bob[order(bob$date2),]
	newDate <- min(unique(bob$date2))
	i <- match(newDate, dates)
	date2 <- dates[i:(i+8)]
	series <- c(1:9)
	rfc <- c(1:9)
	wg <- c(1:9)
	v_series <- c(1:9)
	v_rfc <- c(1:9)
	order <- c(1:9)
	treatment <- c(1:9)
	for (index in 1:9){
		bobt <- bob[which(bob$date2 <= date2[index]),]
		series[index] <- seriesCount(bobt)
		rfc[index] <- rfcCount(bobt)
		wg[index] <- wgCount(bobt)	
		bobc <- bob[which(bob$date2 == date2[index]),]
		order[index] <- orderFinder(bobc)
		treatment[index] <- treatmentFinder(bobc)
	}
	visbob <- bob[which(bob$unlisted == 0),]
	for (index in 1:9){
		bobt <- visbob[which(visbob$date2 <= date2[index]),]
		v_series[index] <- seriesCount(bobt)
		v_rfc[index] <- rfcCount(bobt)
	}
	bobCount <- data.frame(date2, series, rfc, v_series, v_rfc, wg, order, treatment)
	bobCount$authid <- unique(bob$authid)
	return(bobCount)
}

# this function takes in a dataframe,
# calculates a certaint value per period per
# author and returns another dataframe containing this
# information.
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

## this is my attempt to make a more modular function than
# the one above, aimed at adding just one count variable

# library(reshape)

# bobAdder <- function(bob, dates, func, name){
# 	bob <- bob[order(bob$date2),]
# 	newDate <- min(unique(bob$date2))
# 	i <- match(newDate, dates)
# 	date2 <- dates[i:(i+8)]
# 	var <- c()
# 	for (index in 1:9){
# 		var[length(var) +1] <- func(bob[which(bob$date2 < date2[index])])
# 	}
# 	addBob <- data.frame(date2, var)
# 	addBob$authid <- unique(bob$authid)
# 	addBob$newDate <- newDate
# 	addBob <- rename(addBob, c(var = name))
# 	return addBob
# }

# addVarCount <- function(df, func){
# 	aList <- unique(df$authid)
# 	dates <- sort(unique(df$date2))
# 	total <- bobAdder(df[which(df$authid == aList[1]), ], dates)
# 	for (i in 2:length(aList)){
# 		a <- bobAdder(df[which(df$authid == aList[i]), ], dates)
# 		total <- rbind(total, a)
# 	}
# 	return(total)
# }




tsRemove <- "rm(totalCounter, bobMaker, tsRemove, seriesCount, orderMean, rfcCount, wgCount)"




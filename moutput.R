authMaker <- function(auth, dates){
	auth <- auth[order(auth$date2),]
	newDate <- min(unique(auth$date2))
	endDate <- max(unique(auth$date2))
	iNew <- match(newDate, dates)
	iEnd <- match(endDate, dates)
	lngth <- (iEnd - iNew) + 1
	date2 <- dates[iNew:iNew+10]
	period <- c(1:10)

	serCnt <- c(1:10) 	# series
	rfcCnt <- c(1:10) 	# RFC
	wgCnt <- c(1:10)		# working group	

	series <- c(1:10)
	rfc <- c(1:10)
	wg <- c(1:10)

	orderFinder <- function(df){
	if(length(unique(df$order)) == 1){
		return (unique(df$order))
	} 
	return("mix")
	}

	treatmentFinder <- function(df){
		if (sum(df$etal, na.rm = TRUE) == 0 && sum(df$unlisted, na.rm = TRUE) == 0){
			if(sum(df$order == 1) == nrow(df)){
				return("first_no_etal")
			}
			return("no_etal")
		} else if (sum(df$etal) == nrow(df)){
			if (sum(df$unlisted, na.rm=TRUE) == 0){
			return("etal")
	} else if (sum(df$unlisted, na.rm = TRUE) == nrow(df)){
		return("unlisted")
			} 
		}
	return("mix")
	}

	for (i in 1:10){
		ac <- auth[which(auth$date2 <= date2[i]),]
		serCnt[i] <- length(unique(ac$series))
		rfcCnt[i] <- length(unique(ac$rfc))
		wgCnt[i] <- length(unique(ac$wg))
		ap <- auth[which(auth$date2 == date2[i]),]
		series[i] <- length(unique(ap$series))
		rfc[i] <- length(unique(ap$rfc))
		wg[i] <- length(unique(ap$wg))
	}

	authCount <- data.frame(date2, period, serCnt, rfcCnt, wgCnt, 
		 series, rfc, wg)
	authCount$authid <- unique(auth$authid)
	authCount$newDate <- newDate
	authCount$endDate <- endDate
	authCount$length <- lngth
	authCount$startDegree <- unique(auth[which(auth$date2 == newDate),]$degree)
	authCount$treatment <- treatmentFinder(auth[which(auth$date2 == newDate),])
	authCount$order <- orderFinder(auth[which(auth$date2 == newDate),])

	return(authCount)
}

	totalCounter <- function(df){
	aList <- unique(df$authid)
	dates <- sort(unique(df$date2))
	total <- authMaker(df[which(df$authid == aList[1]), ], dates)
	for (i in 2:length(aList)){
		a <- authMaker(df[which(df$authid == aList[i]), ], dates)
		total <- rbind(total, a)
	}
	return(total)
}


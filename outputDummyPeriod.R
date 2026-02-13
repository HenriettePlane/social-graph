# this file contains a function to
# compute the author counts using a dummy period
# to track their inactivity

# this function takes in an input data frame containting information
# about one author, applies a function and returns a different data
# frame containing an calcualtion of a certaint value for each period
authMaker <- function(auth, dates){
	auth <- auth[order(auth$date2),]
	newDate <- min(unique(auth$date2))
	endDate <- max(unique(auth$date2))
	iNew <- match(newDate, dates)
	iEnd <- match(endDate, dates) + 1 # this adds a dummy period at the end
	lngth <- (iEnd - iNew) + 1
	date2 <- dates[iNew:iEnd]
	period <- c(1:lngth)		

	# here I define my variable columns for cumulative variables
	drCnt <- c(1:lngth)		# draft
	serCnt <- c(1:lngth) 	# series
	rfcCnt <- c(1:lngth) 	# RFC
	wgCnt <- c(1:lngth)		# working group
	unCnt <- c(1:lngth)		# unlisted
	fCnt <- c(1:lngth)

	vDrftCnt <- c(1:lngth)	# visible drafts, no et al
	vSerCnt <- c(1:lngth)	# visible series, no et al
	vRfcCnt <- c(1:lngth)	# visible RFC, no et al
	vWgCnt <- c(1:lngth)	# visible working groups
	etalCnt <- c(1:lngth)	# visible and etal

	# these are the period variables
	draft <- c(1:lngth)
	series <- c(1:lngth)
	rfc <- c(1:lngth)
	wg <- c(1:lngth)
	unlisted <- c(1:lngth)
	first <- c(1:lngth)

	vDraft <- c(1:lngth)
	vSeries <- c(1:lngth)
	vRFC <- c(1:lngth)
	vWG <- c(1:lngth)
	etal <- c(1:lngth)

	# This loop is for calculating counts on all activity
	for (i in 1:lngth){
		# calculating cumulative variables
		ac <- auth[which(auth$date2 <= date2[i]),]
		# i calculate draft first
		drCnt[i] <- length(unique(ac$idfile))
		# then I reduce my dataset, for faster computation 
		# and to prevent my treatment count to be confounded
		# by the number of drafts
		ac <- ac[c("series","rfc","wg", "unlisted", "order")]
		ac <- unique(ac)
		# from here I use the reduced set
		serCnt[i] <- length(unique(ac$series))
		rfcCnt[i] <- length(unique(ac$rfc))
		wgCnt[i] <- length(unique(ac$wg))
		unCnt[i] <- sum(ac$unlisted, na.rm = TRUE)
		fCnt[i] <- sum(ac$order == 1)
		# calculating period variables
		ap <- auth[which(auth$date2 == date2[i]),]
		draft[i] <- length(unique(ap$idfile))
		ap <- ap[c("series","rfc","wg","unlisted", "order")]
		ap <- unique(ap)
		# from here I use the reduced set
		series[i] <- length(unique(ap$series))
		rfc[i] <- length(unique(ap$rfc))
		wg[i] <- length(unique(ap$wg))
		unlisted[i] <- sum(ap$unlisted, na.rm = TRUE)
		first[i] <- sum(ap$order == 1)
	}
	# this loop is for calculating visible activity
	va <- auth[which(auth$unlisted == 0),]
	for (i in 1:lngth){
		# calculating cumulative variables
		vac <- va[which(va$date2 <= date2[i]),]

		vDrftCnt[i] <- length(unique(vac$idfile))

		vac <- vac[c("series", "rfc", "wg", "etal")]
		vac <- unique(vac)

		vSerCnt[i] <- length(unique(vac$series))
		vRfcCnt[i] <- length(unique(vac$rfc)) 
		vWgCnt[i] <- length(unique(vac$wg))
		etalCnt[i] <-  sum(vac$etal, na.rm = TRUE)

		vap <- va[which(va$date2 == date2[i]),]
		vDraft[i] <- length(unique(vap$idfile))

		vap <- vap[c("series", "rfc", "wg", "etal")]
		vap <- unique(vap)

		vSeries[i] <- length(unique(vap$series))
		vRFC[i] <- length(unique(vap$rfc))
		vWG[i] <- length(unique(vap$wg))
		etal[i] <- sum(vap$etal, na.rm = TRUE)

	}
	authCount <- data.frame(date2, period, drCnt, serCnt, rfcCnt, wgCnt, unCnt, vDrftCnt, vSerCnt, vRfcCnt, vWgCnt, 
		etalCnt, fCnt, draft, series, rfc, wg, unlisted, first, vDraft, vSeries, vRFC, vWG, etal)
	authCount$authid <- unique(auth$authid)
	authCount$newDate <- newDate
	authCount$endDate <- endDate
	authCount$length <- lngth
	return(authCount)
}

# this function takes in a dataframe,
# calculates a certaint value per period per
# author and returns another dataframe containing this
# information.
totalCounter <- function(df){
	aList <- unique(df$authid)
	dates <- sort(unique(df$date2))
	# this prevents the cummy period for being out of range
	dates[length(dates)+1] <- dates[length(dates)] + 115 
	total <- authMaker(df[which(df$authid == aList[1]), ], dates)
	for (i in 2:length(aList)){
		a <- authMaker(df[which(df$authid == aList[i]), ], dates)
		total <- rbind(total, a)
	}
	return(total)
}




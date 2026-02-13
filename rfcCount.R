# This is a function to count the number of
# rfc's an author has co-authored over a period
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

orderFinder <- function(df){
	if(length(unique(df$order)) == 1){
		return (unique(df$order))
	} 
	else {return(99)}
}

rfcCount <- function(authors){
# building the data frame where I will store my output 
	authid <- NULL
	newDate <- NULL
	degree <- NULL  
	treatment <- NULL
	order <- NULL
	tEnd <- NULL # total number of rfc's in all periods
	t0 <- NULL
	t1 <- NULL # number of rfc's in the first period
	t2 <- NULL # number of rfc's in the seconds period
	t3 <- NULL # etc...
	t4 <- NULL
	t5 <- NULL 
	t6 <- NULL 
	t7 <- NULL 
	t8 <- NULL 
	rfcC <- data.frame(authid, newDate, degree, treatment, order,
		t0, t1, t2, t3, t4, t5, t6, t7, t8, tEnd)

	# getting a list of authors to iterate over
	authorList <- unique(authors$authid)
	dates <- sort(unique(authors$date2))
	## finding the treatment ## 

	for (i in 1:length(authorList)){


		# selcting a single authors' data
		bob <- authors[ which(authors$authid == authorList[i]), c("date2", 
			"authid", "etal", "unlisted", "rfc", "degree", "order")]

		authid <- unique(bob$authid)
		# make a variable for the first date at which bob appears 
		newDate <- min(unique(bob$date2))

		if (newDate > "1999-01-01" && newDate <= "2002-11-21" ){
			# create a smaller dataset of bobs first period
			newBob <- bob[which(bob$date2 == newDate), c("etal", "unlisted", "degree", "order")]
			# bob should only have one degree per period. sanity check ->
			# unique(bob$degree) < unique(bob$date2)
			degree <- max(newBob$degree) 
			treatment <- treatmentFinder(newBob)
			order <- orderFinder(newBob)
			i <- match(newDate, dates)
			bobDates <- dates[i:(i+10)]

			## counting publications per period and 
			# adding them to the data set ##
			bob <- bob[c("date2", "rfc")]
			bob <- na.omit(bob)
			tEnd <- length(unique(bob$rfc))
			t8 <- length(unique(bob[which(bob$date2 < bobDates[10]),]$rfc))
			t7 <- length(unique(bob[which(bob$date2 < bobDates[9]),]$rfc))
			t6 <- length(unique(bob[which(bob$date2 < bobDates[8]),]$rfc))
			t5 <- length(unique(bob[which(bob$date2 < bobDates[7]),]$rfc))
			t4 <- length(unique(bob[which(bob$date2 < bobDates[6]),]$rfc))
			t3 <- length(unique(bob[which(bob$date2 < bobDates[5]),]$rfc))
			t2 <- length(unique(bob[which(bob$date2 < bobDates[4]),]$rfc))
			t1 <- length(unique(bob[which(bob$date2 < bobDates[3]),]$rfc))			
			t0 <- length(unique(bob[which(bob$date2 < bobDates[2]),]$rfc))

			bobsRFC <- data.frame(authid, newDate, degree, treatment, order,
				t0, t1, t2, t3, t4, t5, t6, t7, t8, tEnd)
			rfcC <- rbind(rfcC, bobsRFC)
		}
	}
	return(rfcC)
}

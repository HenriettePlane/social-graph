# Author: Jet van Genuchten
# email: jetvangenuchten@gmail.com

# This file contains a summary of all operations
# I performed on my dataset. It is not a working program,
# more like a log.

## This imports the datasets and libraries I need 
# to start the analysis ##
library(foreign)
auth <- read.dta("idauth_5.dta")
library(igraph)

### Graph building Loop ###
# This gets the list of dates to iterate over
dates <- sort(unique(auth$date2))

# this creates the list we're going to store our graphs in
graphList <- list()
# This is the for loop that extracts and calculates the data for each
for (i in 10:35){
	
	day1 <- dates[i-9]
	day2 <- dates[i]

	## Subsetting the date to the right period.
	subset1 <- subset(auth, day1 <= date2)
	period_set <- subset(subset1, date2 <= day2, select=c(authid, idfile))

	## Building a Graph ##
	# this builds a graph by assuming coauthorship on a draft is a network tie
	# There graph will be undirected and there are no loops
	df_period <- data.frame(period_set$authid, period_set$idfile)
	M <- as.matrix(table(df_period))
	Mrow <- M %*% t(M)
	g <- graph.adjacency(Mrow, weighted=NULL, mode="undirected", diag=FALSE)

	## Key metrics for merging ##
	V(g)$authid <- V(g)$name
	V(g)$date2 <- toString(day2)
	V(g)$unwDegree <- degree(g)
	V(g)$unwConstraint <- constraint(g)
	V(g)$unwCentrality <- betweenness(g)
	## turns the graph into a simple graph ##
	E(g)$weight <- 1 / count.multiple(g)
	g <- simplify(g, edge.attr.comb = "min")
	g$day1 <- day1
	g$day2 <- day2

	V(g)$degree <- degree(g)
	V(g)$constraint <- constraint(g)
	V(g)$centrality <- betweenness(g)
	graphList[[length(graphList)+1]] <- g

}

### extracting the metrics from my graphlist
# and putting them in a mergable data frame ###
local_metrics <- as.data.frame(vertex.attributes(graphList[[1]]))
for (i in 2:26){
	g <- graphList[[i]]
	lm <- as.data.frame(vertex.attributes(g))
	local_metrics <- rbind(local_metrics, lm)
}

### merging the data frames. The first periods, 1994-04-01 untill
# 1997-04-11 fall out of the dataset because no graphs are
# included with data about this period (graph is built out of a 
# network spanning 3 years) ###
authors <- merge(authors, local_metrics, by= c("authid", "date2"), 
	all.authors = TRUE)

### this function selects all authors who enter the
# dataset before a givin time
preDateSelect <- function(dataFrame, date){	
	authid <- NULL
	preDate <- data.frame(authid)
	authorList <- unique(dataFrame$authid)
	for (i in 1: 7146){
		sub <- dataFrame[which(dataFrame$authid == authorList[i]),]
		if (min(sub$date2) < date){
			authid <- sub$authid
			authid <- data.frame(authid)
			preDate <- rbind(preDate, authid)
		}
	} 
	return(dataFrame[ dataFrame$authid %in% unique(preDate$authid), ])
}

#### this function returns a table with an authors id, entry date
# degree on entry date, treatment en publications 
# since the first entry up untill nine periods later
pubData3Y <- function(authors){
# building the data frame where I will store my output 
	authid <- NULL
	newDate <- NULL
	degree <- NULL 
	treatment <- NULL 
	tEnd <- NULL # total number of publications in all periods
	t1 <- NULL # number of publications in the first period
	t2 <- NULL # number of publications in the seconds period
	t3 <- NULL # etc...
	t4 <- NULL
	t5 <- NULL 
	t6 <- NULL 
	t7 <- NULL 
	t8 <- NULL 
	t9 <- NULL 
	pubData3Years <- data.frame(authid, newDate, degree, treatment, tEnd,
		t1, t2, t3, t4, t5, t6, t7, t8, t9)

	# getting a list of authors to iterate over
	authorList <- unique(authors$authid)
	dates <- sort(unique(authors$date2))

	for (i in 1:length(authorList)){


		# selcting a single authors' data
		bob <- authors[ which(authors$authid == authorList[i]), c("date2", 
			"authid", "etal", "unlisted", "series", "degree")]

		authid <- unique(bob$authid)
		# make a variable for the first date at which bob appears 
		newDate <- min(unique(bob$date2))

		# create a smaller dataset of bobs first period
		newBob <- bob[which(bob$date2 == newDate), c("etal", "unlisted", "degree")]
		# bob should only have one degree per period. sanity check ->
		# unique(bob$degree) < unique(bob$date2)
		degree <- max(newBob$degree) 

		## finding the treatment ## 
		treatmentFinder <- function(date, df){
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
		treatment <- treatmentFinder(newDate, newBob)


		## counting publications per period and 
		# adding them to the data set ##
		bobS <- bob[c("date2", "series")]
		i <- match(newDate, dates)
		bobDates <- dates[i:(i+11)]
		tEnd <- length(unique(bobS$series))
		# t12 <- length(unique(bobS$series))
		# bobS <- bobS[ which(bobS$date2 < bobDates[12]), ]
		# t11 <- length(unique(bobS$series))
		# bobS <- bobS[ which(bobS$date2 < bobDates[11]), ]
		# t10 <- length(unique(bobS$series))
		bobS <- bobS[ which(bobS$date2 < bobDates[10]), ]
		t9 <- length(unique(bobS$series))
		bobS <- bobS[ which(bobS$date2 < bobDates[9]), ]
		t8 <- length(unique(bobS$series))
		bobS <- bobS[ which(bobS$date2 < bobDates[8]), ]
		t7 <- length(unique(bobS$series))
		bobS <- bobS[ which(bobS$date2 < bobDates[7]), ]
		t6 <- length(unique(bobS$series))
		bobS <- bobS[ which(bobS$date2 < bobDates[6]), ]
		t5 <- length(unique(bobS$series))
		bobS <- bobS[ which(bobS$date2 < bobDates[5]), ]
		t4 <- length(unique(bobS$series))
		bobS <- bobS[ which(bobS$date2 < bobDates[4]), ]
		t3 <- length(unique(bobS$series))
		bobS <- bobS[ which(bobS$date2 < bobDates[3]), ]
		t2 <- length(unique(bobS$series))
		bobS <- bobS[ which(bobS$date2 < bobDates[2]), ]
		t1 <- length(unique(bobS$series))

		bobsPubData <- data.frame(authid, newDate, treatment, degree, tEnd,
			t1, t2, t3, t4, t5, t6, t7, t8, t9)# t10, t11, t12)
		pubData3Years <- rbind(pubData3Years, bobsPubData)
	}
	return(pubData3Years)
}

### building my supertable of descriptive stats
## not exectly neat but it's there


meanPubs <- function(df, int, treatment){
	# subset to a group 
	sub <- df[which(df$degree == int), ]
	treatment <- treatment
	degree <- int
	t1 <- mean(sub$t1)
	t2 <- mean(sub$t2)
	t3 <- mean(sub$t3)
	t4 <- mean(sub$t4)	
	t5 <- mean(sub$t5)
	t6 <- mean(sub$t6)
	t7 <- mean(sub$t7)
	t8 <- mean(sub$t8)
	t9 <- mean(sub$t9)
	return (data.frame(treatment, degree, t1, t2, t3, t4, t5, t6, t7, t8, t9))
}



supertable <- meanPubs(no_etal, 0, 2, "no_etal")

for (i in 1:4){
	i <- i*2
	table <- meanPubs(no_etal, i, (i+1), "no_etal")
	supertable <- rbind(supertable, table)
	table1 <- meanPubs(etal, i, (i+1), "etal")
	supertable <- rbind(supertable, table1)
	table2 <- meanPubs(unlisted, i, (i+1), "unlisted")
	supertable <- rbind(supertable, table2)
}

meanPubs2 <- function(df, int, treatment){
		# subset to a group 
		sub <- df[which(df$degree > int), ]
		treatment <- treatment
		degree <- "> 9"
		t1 <- mean(sub$t1)
		t2 <- mean(sub$t2)
		t3 <- mean(sub$t3)
		t4 <- mean(sub$t4)	
		t5 <- mean(sub$t5)
		t6 <- mean(sub$t6)
		t7 <- mean(sub$t7)
		t8 <- mean(sub$t8)
		t9 <- mean(sub$t9)
		return (data.frame(treatment, degree, t1, t2, t3, t4, t5, t6, t7, t8, t9))
	}
for (i in 9:9){
	table <- meanPubs2(no_etal, i, "no_etal")
	supertable <- rbind(supertable, table)
	table1 <- meanPubs2(etal, i, "etal")
	supertable <- rbind(supertable, table1)
	table2 <- meanPubs2(unlisted, i, "unlisted")
	supertable <- rbind(supertable, table)

## now I want my data to be split out by number of publications
# in the first period and author position
# for this I need to merge the variable "order" into my dataset
# this is easiest for the people who only have one publication
sub1Pub <- pubStats[which(pubStats$t1 ==1),]
subMerge <- subset(authors, select=c(authid, date2, order))
subMerge <- unique(subMerge)
sub1Pub <- merge(sub1Pub, subMerge, by.x=c("authid", "newDate"), 
	by.y = c("authid", "date2"), all.x = TRUE)
## this has given me some extra rows for authors with different 
#  orders, so I will filter those out.
unDouble <- function(df){
	authorList <- unique(df$authid)
	authors <- df[which(df$authid == authorList[1]),]
	for (i in 2:length(authorList)){
		bob <- df[which(df$authid == authorList[i]),]
		if (nrow(bob) == 1 ){
		authors <- rbind(authors, bob)
		}
	}
	return (authors)
}

sub1Pub <- undouble(sub1Pub)
first <- sub1Pub[which(sub1Pub$order == 1),]
no_etal <- first[which(first$treatment == "no_etal"),]
etal <- first[which(first$treatment == "etal"), ]
unlisted <- first[which(first$unlisted == "unlisted"), ]

## writing a new table containing summary stats of first authors
supertable <- meanPubs(no_etal, 1, "no_etal")

for (i in 1:9){
	table <- meanPubs(no_etal, i, "no_etal")
	supertable <- rbind(supertable, table)
	table1 <- meanPubs(etal, i, "etal")
	supertable <- rbind(supertable, table1)
}

meanPubs2 <- function(df, int, treatment){
		# subset to a group 
		sub <- df[which(df$degree > int), ]
		treatment <- treatment
		degree <- "> 9"
		t1 <- mean(sub$t1)
		t2 <- mean(sub$t2)
		t3 <- mean(sub$t3)
		t4 <- mean(sub$t4)	
		t5 <- mean(sub$t5)
		t6 <- mean(sub$t6)
		t7 <- mean(sub$t7)
		t8 <- mean(sub$t8)
		t9 <- mean(sub$t9)
		return (data.frame(treatment, degree, t1, t2, t3, t4, t5, t6, t7, t8, t9))
	}
for (i in 9:9){
	table <- meanPubs2(no_etal, i, "no_etal")
	supertable <- rbind(supertable, table)
	table1 <- meanPubs2(etal, i, "etal")
	supertable <- rbind(supertable, table1)
}

### Having finished my analysis of the publication data
## I will now move on to analyzing social network data 02-11-15

## this function adds periods to the local_metrics, so they can be split
# out and can be analyzed accordingly

mp <- function(prep){
	period <- c("t0","t1", "t2", "t3", "t4", "t5", "t6", "t7", "t8", "t9")
	bob1000 <- prep[which(prep$authid == 1000),]
	bob1000 <- bob1000[1:10,]
	periodMetrics <- cbind(bob1000, period)
	for (i in 1:length(unique(prep$authid))){
		bob <- prep[which(prep$authid == unique(prep$authid)[i]),]
		if (nrow(bob) >= 10){
			bob <- bob[1:10,] # this selects the first ten rows
			bob <- cbind(bob, period)
			periodMetrics <- rbind(periodMetrics, bob)
		}
	}
	return (unique(periodMetrics))
}

# this function  calculates the mean degree per period, per
# starting degree
meanDegree <- function(df){
	period1 <- df[which(df$period == "t0"),]
	sub <- period1[which(period1$degree == 1),]
	sub <- df[ df$authid %in% sub$authid,]
	ag <- aggregate(sub$degree, 
			list(sub$period), mean)
	ag$degree <- 1
	agn <- reshape(ag, timevar="Group.1", idvar="degree",  direction="wide")
	names(agn)[-1]<- as.character(ag$Group.1)
	pdeg <- agn
	for (n in 2:15){
		sub <- period1[which(period1$degree == n),]
		sub <- df[ df$authid %in% sub$authid,]
		ag <- aggregate(sub$degree, 
				list(sub$period), mean)
		ag$degree <- n
		agn <- reshape(ag, timevar="Group.1", idvar="degree",  direction="wide")
		names(agn)[-1]<- as.character(ag$Group.1)
		pdeg <- rbind(pdeg, agn)
	}
	return (pdeg)
}

## this function calculates the mean centrality per period,
# per starting degree
meanCentrality <- function(df){
	period1 <- df[which(df$period == "t0"),]
	sub <- period1[which(period1$degree == 1),]
	sub <- df[ df$authid %in% sub$authid,]
	ag <- aggregate(sub$centrality, 
			list(sub$period), mean)
	ag$degree <- 1
	agn <- reshape(ag, timevar="Group.1", idvar="degree",  direction="wide")
	names(agn)[-1]<- as.character(ag$Group.1)
	pdeg <- agn
	for (n in 2:15){
		sub <- period1[which(period1$degree == n),]
		sub <- df[ df$authid %in% sub$authid,]
		ag <- aggregate(sub$centrality, 
				list(sub$period), mean)
		ag$degree <- n
		agn <- reshape(ag, timevar="Group.1", idvar="degree",  direction="wide")
		names(agn)[-1]<- as.character(ag$Group.1)
		pdeg <- rbind(pdeg, agn)
	}
	return (pdeg)
}

sub1Pub <- unDouble(sub1Pub)
other <- sub1Pub[which(sub1Pub$order >= 2),]
other_no_e <- other[which(other$treatment == "no_etal"),]
other_e <- other[which(other$treatment == "etal"), ]
other_un <- sub1Pub[which(sub1Pub$treatment == "unlisted"), ]

## example of how I calculate the metrics
# ont the different groups and then rebind
# and sort them, (pm is the result of applying
# mp to local_metrics) 



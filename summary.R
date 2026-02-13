# here I save a nice and neat summary of the code and script 
# I've ran so far

### This imports the datasets and libraries we need to start the analysis ###
library(foreign)
authors <- read.dta("Documents/Innovation/Data/idauth_5.dta")
idpanel <- read.dta("...filepath to/Idpanel1.dta")
aip <- merge(authors, idpanel, by=idfile)
library(igraph)


### Here the calculation of network metrics starts ###

## first I calculate the metrics of the complete network ##
# This builds the dataframe on which we append the calculated values.
degree <- NULL
constraint <- NULL
centrality <- NULL
authid <- NULL
date2 <- NULL
local_metrics <- data.frame(degree, constraint, centrality, authid, date2)


# This gets the list of dates to iterate over
dates <- sort(unique(auth$date2))

# This is the for loop that extracts and calculates the data for each period
# I ran it twice, the first 9 periods build up to a network, so there
# the for loop is "for (i in 1:9){ day1 <- dates[1] day2 <- dates[i]"
for (i in 10:35){
	
	day1 <- dates[i-9]
	day2 <- dates[i]

	## Subsetting the date to the right period.
	subset1 <- subset(auth, day1 <= date2)
	period_set <- subset(subset1, date2 <= day2, select=c(authid, idfile))

	## Building a Graph ##
	# this builds a graph by assuming coauthorship on a draft is a network tie
	# There graph will be undirected and there are no loops
	df_period <- data.frame(period_set$authid, plseriod_set$idfile)
	M <- as.matrix(table(df_period))
	Mrow <- M %*% t(M)
	g <- graph.adjacency(Mrow, weighted=NULL, mode="undirected", diag=FALSE)

	## Local Metrics ##
	# this block sets the local metrics of the 
	# vertices as vertex attributes
	V(g)$degree <- degree(g)
	V(g)$constraint <- constraint(g)
	V(g)$centrality <- betweenness(g)
	V(g)$authid <- V(g)$name
	V(g)$date2 <- toString(day2)

	# this returns vertex attributes as a data frame
	local_metrics2 <- as.data.frame(vertex.attributes(g))
	local_metrics <- rbind(local_metrics, local_metrics2)


}
	
## here I calculated the metrics on the visible network ##

# this builds the dataframe I append my results to
idegree <- NULL
iconstraint <- NULL
icentrality <- NULL
authid <- NULL
date2 <- NULL
local_metrics_i <- data.frame(idegree, iconstraint, icentrality, authid, date2)

# This selects the part of the dataset that forms the visible network,
# either publications where the author is listed first after an etal
# or the publications that had the full author list
listed <- aip[which(aip$etal.x == 1 & aip$unlisted == 0),]
no_etal <- aip[which(aip$etal.x ==0),]
visible <- rbind(listed, no_etal)

# the lsit of periods to iterate over
datesi <- sort(unique(visible$date2))

# This is the for loop that extracts and calculates the local metrics
# for each period for the visible network
for (i in 10:35){
	
	day1 <- datesi[1]
	day2 <- datesi[i]

	## Subsetting the date to the right period.
	subset1 <- subset(visible, day1 <= date2)
	period_set <- subset(subset1, date2 <= day2, select=c(authid, idfile))

	## Building a Graph ##
	# this builds a graph by assuming coauthorship on a draft is a network tie
	# There graph will be undirected and there are no loops
	df_period <- data.frame(period_set$authid, period_set$idfile)
	M <- as.matrix(table(df_period))
	Mrow <- M %*% t(M)
	g <- graph.adjacency(Mrow, weighted=NULL, mode="undirected", diag=FALSE)

	## Local Metrics ##
	# this block sets the local metrics of the 
	# vertices as vertex attributes
	V(g)$idegree <- degree(g)
	V(g)$iconstraint <- constraint(g)
	V(g)$icentrality <- betweenness(g)
	V(g)$authid <- V(g)$name
	V(g)$date2 <- toString(day2)

	# this returns vertex attributes as a data frame
	local_metrics2 <- as.data.frame(vertex.attributes(g))
	local_metrics_i <- rbind(local_metrics_i, local_metrics2)


}

### now I merge the calculated metrics back into the bigger dataset,
  # leftjoining aip with local_metrics, using the combination of
  # authid and date2 as a key
aiplm <- merge(aip, local_metrics1, by = c("authid", "date2"), all.aip = TRUE)
# because my network becomes rather big, I take out some variables
vars <- c("authid", "date2", "idfile", "etal.x", "unlisted", "degree", 
			"constraint", "centrality", "n_author")
networkc <- aiplm5[vars]
# now I merge in the "visible" network metrics
networkv <- merge(networkc, local_metrics_i, by = c("authid", "date2"),
			 		all.x = TRUE)


# here I order the data set so I can apply panel data tools on it
network_vo <- networkv[ order(networkv$date2, networkv$authid),]

### finding new entries in the network and their starting position ###
# this loop goes across all authid's, 7397 is the number of unique
# authors. ua is unique authors
ua <- unique(network_vo$authid)
# data frames to bind my subjects to
authid <- NULL
date2 <- NULL
idfile <- NULL
etal.x <- NULL
unlisted <- NULL
degree <- NULL
constraint <- NULL
centrality <- NULL
n_author <- NULL
name <- NULL
idegree <- NULL
iconstraint <- NULL
icentrality <- NULL

# the three data frames I bind my subjects to: new_no_e means new and 
# no etal, new_e means new and etal but listed and new_un means new and
# etal and unlisted.
new_no_e <- data.frame(authid, date2, idfile, etal.x, unlisted, degree, 
	constraint, centrality, n_author, name, idegree, iconstraint, icentrality)
new_e <- data.frame(authid, date2, idfile, etal.x, unlisted, degree, 
	constraint, centrality, n_author, name, idegree, iconstraint, icentrality)
new_un <- data.frame(authid, date2, idfile, etal.x, unlisted, degree, 
	constraint, centrality, n_author, name, idegree, iconstraint, icentrality)

for (i in 1:7397){
	# selecting each individual subject and adding them 
	# to the group I want to study
	sub <- network_vo[ which(network_vo$authid == ua[i]), ]
	sub_first <- sub[ which(sub$date2 == min(sub$date2)), ]
	if (sub_first$etal.x == 0){
		new_no_e <- rbind(new_no_e, sub_first)
	}	
	if (sub_first$etal.x == 1 && sub_first$unlisted == 0) {
		new_e <- rbind(new_e, sub_first)
	}
	if (sub_first$etal.x == 1 && sub_first$unlisted == 1) {
		new_un <- rbind(new_un, sub_first)
	}

}

# now I make three subsets of my larger network to study the groups 
# by themselves
e <- network_vo[ network_vo$authid %in% unique(new_e$authid), ]
no_e <- network_vo[ network_vo$authid %in% unique(new_no_e$authid), ]
no_e2 <- no_e[ which(no_e$date2 > "2000-03-30"),]
un <- network_vo[ network_vo$authid %in% unique(new_un$authid), ]

# getting the avarage number of drafts per group
nrow(no_e2)/length(unique(no_e2$authid))
nrow(e)/length(unique(e$authid))
nrow(un)/length(unique(un$authid))

# function for getting the number of publications for the authors in 
# a dataset, brute force style
pubs <- function(dataset, variable){
	people <- unique(dataset$authid)
	# subs <- dataset$authid
	npub <- NULL
	authid <- NULL
	npubs <- data.frame(authid, npub)

	for (i in 1:length(people)){
		p <- dataset[ which(dataset$authid == people[i]), ]
		npub <- length(unique(p$variable))
		authid <- people[i]
		anp <- data.frame(authid, npub)
		npubs <- rbind(npubs, anp)
	}
	return (npubs)
}




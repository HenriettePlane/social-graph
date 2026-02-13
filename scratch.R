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
	for (n in 2:10){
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
	for (n in 2:10){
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

sub1Pub <- pubStats[which(pubStats$t1 ==1),]
subMerge <- subset(authors, select=c(authid, date2, order))
subMerge <- unique(subMerge)
sub1Pub <- merge(sub1Pub, subMerge, by.x=c("authid", "newDate"), 
	by.y = c("authid", "date2"), all.x = TRUE)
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

sub1Pub <- unDouble(sub1Pub)
other <- sub1Pub[which(sub1Pub$order >= 2),]
other_no_e <- other[which(other$treatment == "no_etal"),]
other_un <- sub1Pub[which(sub1Pub$treatment == "unlisted"), ]
one <- pm[pm$authid %in% other_no_e$authid,]
oun <- pm[pm$authid %in% other_un$authid, ]
mdone <- meanDegree(one)
mdone$treatment <- "other_no_etal"
mdoun <- meanDegree(oun)
mdoun$treatment <- "other_unlisted"
mdother <- rbind(mdoun, mdone)
mdother <- mdother[with(mdother, order(degree)),]


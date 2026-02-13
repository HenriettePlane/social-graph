# this function calculates the mean metric for different 
# groups per period, works on the period metrics data frame, metric
# needs to be inserted as sub$metric
meanMetricPeriod <- function(df){
	period0 <- df[which(df$period == "t0"),]
	iter <- sort(unique(period0$degree))
	sub <- period0[which(period0$degree == iter[1]),]
	sub <- df[ df$authid %in% sub$authid,]
	ag <- aggregate(sub$degree, 
			list(sub$period), mean)
	ag$degree <- iter[1]
	agn <- reshape(ag, timevar="Group.1", idvar="degree",  direction="wide")
	names(agn)[-1]<- as.character(ag$Group.1)
	agn$n <- nrow(sub)/10
	pdeg <- agn
	for (i in 2:length(iter)){
		sub <- period0[which(period0$degree == iter[i]),]
		sub <- df[ df$authid %in% sub$authid,]
		ag <- aggregate(sub$degree, 
				list(sub$period), mean)
		ag$degree <- iter[i]
		agn <- reshape(ag, timevar="Group.1", idvar="degree",  direction="wide")
		names(agn)[-1]<- as.character(ag$Group.1)
		agn$n <- nrow(sub)/10
		pdeg <- rbind(pdeg, agn)
	}
	return (pdeg)
}

# this function calculates overall avarage metrics for two different data frames
# that are subsets from the period data frame
meanMetric <- function(df_1, df_2, name1, name2, var1, var2){
	df1 <- aggregate(var1, list(df_1$period), mean)
	df2 <- aggregate(var2, list(df_2$period), mean)
	df1$treatment <- name1
	df2$treatment <- name2
	df <- rbind(df1, df2)
	df <- reshape(df, timevar="Group.1", idvar="treatment", direction="wide")
	names(df)[-1]<- as.character(df1$Group.1)
	return(df)
}
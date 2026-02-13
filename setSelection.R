# this file contains function to select sets from
# my dataset and merge them

# control <- authors$authid[which(authors$etal == 0)]
# etal <- authors$authid[which(authors$etal == 1)]
# unlisted <- authors$authid[which(authors$unlisted == 1)]

# control <- setdiff(control, etal)
# control <- setdiff(control, unlisted)
# rm(etal, unlisted)

mergeAuthorsDates <- function(df1, df2){
	return(merge(df1, df2, by=c("authid", "date2"), all.df1 = TRUE))
}

mergeIdFile <- function(df1, df2){
	return(merge(df1, df2, by=c("idfile"), all.df1=TRUE))
}

# the idea is to build a merging function that checks
# to see if there is a difference between the old
# set and the new one and returns the reason for that difference to me
mergeCheck <- function(dfNew, dfOld){
	vars <- names(dfOld)
	new <- dfNew[vars]
	return (setdiff(new, dfOld))
}

# returns the difference in number of authors contained in my sets
sameNAuth <- function(df1, df2){
	return(length(unique(df1$authid)) - length(unique(df2$authid)))
}

# returns the difference in number of different observation between
# any two variables in the same or a different dataset
sameN <- function(var1, var2){
	return(length(unique(var1)) - length(unique(var2)))
}

# returns the difference in total number of observation between
# two datasets
sameR <- function(df1, df2){
	return(nrow(df1) - nrow(df2))
}

# this function returns a string with changed names for a dataset

library("reshape")
newNames <- function(df, indicator){
	vars = c()
	for (i in 1:length(names(df))){ 
		vars[length(vars)+1] = paste(indicator + names(df)[i])
	}
	return vars
} 


changeNames <- function(df, label){
	new <- newNames(df, label)
	for ()
}







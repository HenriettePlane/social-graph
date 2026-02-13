# this file contains a function that merges two dataframes 
# and tests to see which observations got lost in the merge
# do I want to return a summary? And outcome?

mergeCheck <- function(df1, df2, vars){
	new <- merge(df1, df2, by=c(vars), all.df1=TRUE)
	difference <- list()

}


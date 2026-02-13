# this function puts two dataframes together
# and sorts them by degree
sortBind <- function(df1, df2, name1, name2){
	df1$treatment <- name1
	df2$treatment <- name2
	dfRes <- rbind(df1, df2)
	dfRes <- dfRes[order(dfRes$degree),]
	return(dfRes)
}
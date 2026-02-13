# returns df1 based on the intersection of 
# authors in df1 and df2
sAuthors <- function(df1, df2){
	return(df1[df1$authid %in% df2$authid,])
}

# function that takes in a data frame and
# a list of dataframes and makes a pack
# based on intersection
packFilter <- function(df, dfList){
	pack <- list()
	for (i in 1:length(dfList)){
	pack[[length(pack)+1]] <- sAuthors(df, dfList[[i]])
	}
	return(pack)
}

# returns a list with a function applied ot each 
# data frame
unpack <- function(dfList, func){
	pack <- list
	for (i in 1:length(dfList)){
	pack[[length(pack)+1]] <- func(dfList[[i]])
	}
	return(pack)
}

pRemove <- function(){
	return("rm(packFilter, unpack, sAuthors)") 
}
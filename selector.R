# this file contains functions to select certain subgroups
# from a dataset

# returns all rows with treatment "etal"
sEtal <- function(df){
	return(df[which(df$treatment == "etal"),])
}
# returns all rows with treatment "unlisted"
sUnlisted <- function(df){
	return(df[which(df$treatment == "unlisted"),])
}

# returns all rows with treatment "no_etal"
sNo_etal <- function(df){
	return(df[which(df$treatment == "no_etal"),])
}

# a general function that takes in two arguments
# and returns a subset based on the given treatment
sTreatment <- function(df, treatment){
	return(df[which(df$treatment == treatment),])
}

# returns df1 based on the intersection of 
# authors in df1 and df2
sAuthors <- function(df1, df2){
	return(df1[df1$authid %in% df2$authid,])
}
# returns rows with a degree bigger than n
sDegree <- function(df, n){
	return(df[which(df$degree > n), ])
}
# returns a df containing authors with a certain
# value in t0 
st0 <- function(df, n){
	return(df[which(df$t0 == n),])
}

# returns a dataset containing first authors
sFirst <- function(df){
	return(df[which(df$order == 1),])
}

# returns a dataset containing other authors
sRest <- function(df){
	un <- df[which(df$treatment == "unlisted"),]
	sub <- df[which(df$order > 1),]
	sub <- sub[which(df$order < 99),]
	res <- rbind(un, sub)
}

# takes in a dataframe and creates my relevant subsetss
sPack <- function(df){
	first <- sFirst(df)
	rest <- sRest(df)
	etal <- sEtal(df)
	fNo_etal <- sNo_etal(first)
	unlisted <- sUnlisted(df)
	rNo_etal <- sNo_etal(rest)
	pack <- list(first, rest, etal, fNo_etal, unlisted, rNo_etal)
	return(pack)
}

# returns a string to remove all created formula's
remove <- function(){
	return("rm(sEtal, sDegree, sUnlisted, sNo_etal, sTreatment, sAuthors, sFirst, sRest, sPack, remove)")
}





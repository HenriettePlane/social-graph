# this file contaings functions to quickly test some
# parts of my code

# returns the difference in number of authors contained in my sets
sameNAuth <- function(df1, df2){
	return(length(unique(df1$authid)) - length(unique(df2$authid)))
}

# returns the difference in number of different observation between
# any two variables in the same or a different dataset
sameN <- function(var1, var2){
	return(length(unique(var1)) - length(unique(var2)))
}


# this file contains my algorithm to select groups within which to 
# run my regression


# this function returns a dataframe of authors
# who start out with one series
start <- function(df, p, s){
	p1 <- df[which(df$period == p),]
	p1s1 <- p1[which(p1$series == s),]
	p1s1 <- df[df$authid %in% p1s1$authid,]
	return(p1s1)
}

cs11 <- start[cs, 1, 1]

fcs11 <- cs11[which]

cs1121 <- start[cs11, 2, 1]
cs1122 <- start[cs11, 2, 2]







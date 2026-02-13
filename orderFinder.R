# this function determines the position of an
# author in the list of authors on a draft

orderFinder <- function(df){
	if(length(unique(df$order)) == 1){
		return(df$order)
	} 
	return("mix")
}
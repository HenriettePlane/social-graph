# this function returns the treatment of an author in 
# a certain period.
treatmentFinder <- function(df){
	if (sum(df$etal) == 0 && sum(df$unlisted) == 0){
		return("no_etal")
	} else if (sum(df$etal) == nrow(df)){
		if (sum(df$unlisted) == 0){
			return("etal")
		} else if (sum(df$unlisted) == nrow(df)){
			return("unlisted")
		} 
	}
	return("mix")
}
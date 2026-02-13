
codify <- function(select){
	select$etal <- 0
	select$etal[select$treatment == "etal"] <- 1
	select$no_etal <-0
	select$no_etal[select$treatment == "no_etal"] <- 1
	select$unlisted <-0
	select$unlisted[select$treatment == "unlisted"] <- 1
	select$first_no_etal <-0
	select$first_no_etal[select$treatment == "first_no_etal"]  <- 1
	select$mix <- 0
	select$mix[select$treatment == "mix"] <- 1
	return(select)
}



e3 <- aiplm5[ aiplm5$authid %in% unique(new_e$authid), ]
no_e3 <- aiplm5[ aiplm5$authid %in% unique(new_no_e$authid), ]
no_e3 <- aiplm5[ which(no_e3$date2 > "2000-03-30"),]
un3 <- aiplm5[ aiplm5$authid %in% unique(new_un$authid), ]



pubs <- function(dataset){
	people <- unique(dataset$authid)
	# subs <- dataset$authid
	npub <- NULL
	authid <- NULL
	npubs <- data.frame(authid, npub)

	for (i in 1:length(people)){
		p <- dataset[ which(dataset$authid == people[i]), ]
		npub <- length(unique(p$series.x))
		authid <- people[i]
		anp <- data.frame(authid, npub)
		npubs <- rbind(npubs, anp)
	}
	return (npubs)
}

e3pub <- pubs(e3)
noe3pub <- pubs(no_e3)
un3pub <- pubs(un3)
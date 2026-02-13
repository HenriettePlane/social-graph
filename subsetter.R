# this script opens and subset the data to form the data frame 
# I want to analyse

# read my datasets
library(foreign)
idpanel <- read.dta(IdPanel1.dta)
authors <- read.dta(idauth_5.dta)

# extract interesting variables
auth_sub <- subset(authors, select=c(authid, date2, idfile,
			unlisted))

panel_sub <- subset(idpanel, select=c(idfile, wgDum, rfcDum, wg, 
			rfc, newJoin, prevJoin, wg_pubn, n_author, etal, lastdraft, rfcPubDate,
			rfctype, date, nver,
			series, pubCohort))
# merge them by idfile to create a set that contains one 
# observation per author
auth_panel <- merge(auth_sub, panel_sub, by="idfile")

# filtering out the non published drafts
rfcpanel <- subset(auth_panel, rfcDum == 1)

# cutting the data in three pieces
# no_etal contains observations with the full list of authors
no_etal <- subset(rfcpanel, etal == 0)

etal <- subset(rfcpanel, etal == 1)
# unlisted means someone authored but wasn't listed
unlisted <- subset(etal, unlisted == 1)
# listed means someone authored and listed
listed <- subset(etal, unlisted == 0)

# visible is the subset of publications with a visible network
visible <- rbind(no_etal, listed)

# selecting a group of people who are new to the network in that period
new9808 <- auth_panel[ which(auth_panel$date2 == "1998-08-28" & auth_panel$newDum ==1), ]
# subsetting the group to the people wih a below mean constraint
new98lc <- new9808[ which(new9808$constraint < 0.8736),]
new98hc <- new9808[ which(new9808$constraint > 0.8736),]




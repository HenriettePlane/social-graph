# path = Documents/innovation/Data/descriptive_stats.R
# this file contains my code for extracting 
# descriptive stats

# first I make to subsets that contain my relevant data
auth_sub <- subset(authid_local_m, select=c(authid, date2, idfile,
			unlisted, constraint, centrality, degree))

panel_sub <- subset(idpanel, select=c(idfile, wgDum, rfcDum, wg, 
			rfc, newJoin, prevJoin, wg_pubn, n_author, etal, lastdraft, rfcPubDate,
			rfctype, date, nver,
			series, pubCohort))

auth_panel <- merge(auth_sub, panel_sub, by="idfile")		

# filtering out the non published drafts
rfcpanel <- subset(auth_panel, rfcDum == 1)

# cutting the data in three pieces
no_etal <- subset(rfcpanel, etal == 0)

etal <- subset(rfcpanel, etal == 1)
unlisted <- subset(etal, unlisted == 1)
listed <- subset(etal, unlisted == 0)


library(psych)
library(doBy)

by(.., date2, summary)

# dataset used 12-04-14 for visible graph
listed <- aip[which(aip$etal == 1 & aip$unlisted == 0),]
> no_etal <- aip[which(aip$etal ==0),]
> visible <- rbind(listed, no_etal)

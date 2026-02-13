# sub1Pub <- pubStats[which(pubStats$t0 ==1),]
# subMerge <- subset(authors, select=c(authid, date2, order))
# subMerge <- unique(subMerge)
# sub1Pub <- merge(sub1Pub, subMerge, by.x=c("authid", "newDate"), 
# 	by.y = c("authid", "date2"), all.x = TRUE)
# ## this has given me some extra rows for authors with different 
# #  orders, so I will filter those out.
# unDouble <- function(df){
# 	authorList <- unique(df$authid)
# 	authors <- df[which(df$authid == authorList[1]),]
# 	for (i in 2:length(authorList)){
# 		bob <- df[which(df$authid == authorList[i]),]
# 		if (nrow(bob) == 1 ){
# 		authors <- rbind(authors, bob)
# 		}
# 	}
# 	return (authors)
# }
# rm(subMerge)

# sub1Pub <- unDouble(sub1Pub)
first <- sub1Pub[which(sub1Pub$order == 1),]
f_no_etal <- first[which(first$treatment == "no_etal"),]
etal <- first[which(first$treatment == "etal"), ]
rest <- sub1Pub[which(sub1Pub$order > 1),]
r_no_etal <- rest[which(rest$treatment == "no_etal"),]
unlisted <- sub1Pub[which(sub1Pub$treatment == "unlisted"),]
rest <- rbind(rest, unlisted)

# comment these lines out if you want to keep series, rather than
# rfc counts to work on


# f_no_etal <- rfcCount[ rfcCount$authid %in% f_no_etal$authid,] 
# etal <- rfcCount[ rfcCount$authid %in% etal$authid,]
# f_no_etal$treatment <- "no-etal"
# etal$treatment <- "etal"
# first <- rbind(f_no_etal, etal)

# unlisted <- rfcCount[ rfcCount$authid %in% unlisted$authid,]
# r_no_etal <- rfcCount[ rfcCount$authid %in% r_no_etal$authid,]
# r_no_etal$treatment <- "no_etal"
# unlisted$treatment <- "unlisted"
# rest <- rbind(r_no_etal, unlisted)
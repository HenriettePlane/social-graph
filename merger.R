# this script merges my graph metrics back into my sets and runs a few tests
# the set of observations with an invisible network is bigger than the 
# set without them, so beware of that when merging.

rfcpi <- merge(rfcpanel, local_metrics_i, by=c("authid", "date2"))
nrow(rfcpi)
length(unique(rfcpi$date2))

rfcp <- merge(rfcpi, local_metrics_v, by=c("authid", "date2"), all.rfcpi=TRUE)
nrow(rfcp)
length(unique(rfcp$date2))

visi <- merge(visible, local_metrics_i, by=c("authid", "date2"))
nrow(visi)
length(unique(visi$date2))

vis <- merge(visi, local_metrics_v, by=c("authid", "date2"), all.visi=TRUE)
nrow(vis)
length(unique(vis$date2))

uli <- merge(unlisted, local_metrics_i, by=c("authid", "date2"))
nrow(uli)
length(unique(uli$date2))

ul <- merge(uli, local_metrics_v, by=c("authid", "date2"), all.uli=TRUE)
nrow(ul)
length(unique(ul$date2))

# from here on we're creating new dummies
# Dummie for wether someone is new
$newDum <- ifelse(($n_author - 1) == $idegree, 1, 0)

# shows me which period has the most new entrants
newt <- table(rfcp$newDum, rfcp$date2)
margin.table(newt, 2)
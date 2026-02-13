# this file is the code I use to select the three subsets: 
# people who enter the network with a full author list
# people who enter the network as a visible author but with 
# obscured co authors and people who enter the network as 
# an obscured co author.
# ndates <- unique(no_e2$date2)

# day <- ndates[2]

# tnoe_1 <- new_no_e[ which(new_no_e$date2 == day), ]
# tun_1 <- new_un[ which(new_un$date2 == day), ]
# te_1 <- new_e[ which(new_e$date2 == day), ]

# no1 <- no_e2[ no_e2$authid %in% unique(tnoe_1$authid), ]
# e1 <- e[ e$authid %in% unique(te_1$authid), ]
# un1 <- un[ un$authid %in% unique(tun_1$authid), ]

# sumno1 <- by(no1$degree, no1$date2, summary)
# sume1 <-

> no_elast <- no_e2[ which(no_e2$date2 > "2004-08-6"), ]
> elast <- e[ which(e$date2 > "2004-08-6"), ]
> unlast <- un[ which(un$date2 > "2004-08-06"), ]
> nrow(elast)
[1] 597
> nrow(no_elast)
[1] 6429
> nrow(unlast)
[1] 1951
> elast <- e[ which(e$date2 > "2004-08-06"), ]
> nrow(elast)
[1] 597
> no_elast <- no_e2[ which(no_e2$date2 > "2004-08-06"), ]
> summary(no_elast$degree)
   Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    0.0    20.0    62.0   191.8   166.0  2538.0 
> summary(elast$degree)
   Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    0.0    13.0    44.0   104.9   125.0  1193.0 
> summary(unlast$degree)
   Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    1.0    12.0    42.0   154.8   129.5  1392.0 
> 
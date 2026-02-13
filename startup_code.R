# path = Documents/Innovation/Data/startup_code.R

# this imports the libraries and the dataset we need
library(foreign)
authors <- read.dta("Documents/Innovation/Data/idauth_5.dta")
idPanel <- read.dta(".../IdPanel1.dta")
aip <- merge(authors, idPanel, by="idfile")



library(igraph)

global_metrics <- 
local_metrics <- 



# after the loop is done
merge(auth, local_metrics, by=c("authid", "date2"))
# this file loads my necessary datasets and libraries 
# for my anaylysis

library("foreign")
library("igraph")

authors <- read.dta("idauth_5.dta")
idPanel <- read.dta("IdPanel1.dta 2")

vars <- c("authid", "idfile", "order",
 "etal", "unlisted", "series", "date2")

authors <- authors[vars]

vars <- c("rfc", "idfile")

idPanel <- idPanel[vars]

rm(vars)

authors <- merge(authors, idPanel, by= c("idfile"), all.authors = TRUE)

authors <- merge(authors, local_metrics, by= c("authid", "date2"), 
	all.authors = TRUE)
## this file outputs my series counts

library("reshape")
library("xlsx")

rfcUn <- pubsSplitByVar(unlisted, unlisted$degree)
rfcNR <- pubsSplitByVar(r_no_etal, r_no_etal$degree)
rfcUn <- rename(rfcUn, c(value = "degree"))
rfcNR <- rename(rfcNR, c(value = "degree"))
rfcDR <- sortBind(rfcNR, rfcUn, "no_etal", "unlisted")
write.xlsx(rfcDR, "excel/oneSeriesPeriod0/seriesByDegreeRest.xlsx")

rfcR <- pubsSplitByVar(rest, rest$treatment)
write.xlsx(rfcR, "excel/oneSeriesPeriod0/seriesRest.xlsx")


rfcNF <- pubsSplitByVar(f_no_etal, f_no_etal$degree)
rfcE <- pubsSplitByVar(etal, etal$degree)
rfcE <- rename(rfcE, c(value="degree"))
rfcNF <- rename(rfcNF, c(value="degree"))
rfcDF <- sortBind(rfcNF, rfcE, "no_etal", "etal")
write.xlsx(rfcDF, "excel/oneSeriesPeriod0/seriesByDegreeFirst.xlsx")

fnoed2 <- f_no_etal[which(f_no_etal$degree >1),]
f <- rbind(fnoed2, etal)
rfcF <- pubsSplitByVar(f, f$treatment)
write.xlsx(rfcF, "excel/oneSeriesPeriod0/seriesFirstD2.xlsx")

rm(etal, f, f_no_etal, first, fnoed2, r_no_etal, rest, 
	rfcDF, rfcDR, rfcE, rfcF, rfcNF, rfcNR, rfcR, rfcUn)
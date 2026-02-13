# this file contains color schemes for making graphs prettier

#snow, slategray and skyblue from light to dark, ten variables:
sld <- c("snow1", "slategray1","skyblue1", "snow2", "slategray2", 
	"skyeblue2", "snow3", "slategray3", "skyblue3", "snow4")

# snow, slategray and skyeblue from dark to light, ten variables:

sdl <- c("skyblue4", "slategray4", "snow4", "skyblue3", "slategray3","snow3",  
	"skyblue2", "slategray2", "snow2", "skyblue1")

# this function puts out the totals and percentages of a given variable 
# in my dataset. Needs improvement
pct <- function(var){
	total <- summary(var)
	l <- length(total)
	percent <- c(1:l)
	s <- sum(total)
	for (i in 1:l){
		percent[i] <- (paste(round((total[i]/s)*100), "%", sep=""))
	}
	return(t(rbind(total, percent)))
}

# the golden bear scheme
				R	G	B	Hex
Other			49	74	112	#314A70
Unlisted		122	159	218	#709FDA
No et al		168	193	230	#A8C1E6
first			91	87	60	#5B573C
first no etal	204	199	167	#CCC7A7
etal			161	153	105	#A19969
mix				196	196	196	#C4C4C4

# my ms office scheme
				R	G	B		R approx name
Other			70	108	122		CadetBlue4
Unlisted		97	149	170		CadetBlue3
No et al		178	213	227		CadetBlue1
first			151	92	22		chocolate2
first no etal	239	202	162		burlywood1
etal			211	127	31		chocolate3
mix				196	196	196		grey77


colt <- c("chocolate2","CadetBlue1","CadetBlue3","grey77","burlywood1")



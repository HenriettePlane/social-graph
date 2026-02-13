# Author: Jet van Genuchten
# email: jetvangenuchten@gmail.com
# this file contains functions that work on my list of graphs

calcLocalMetrics <- function(graphList, vertexattribute){
	for (i in 1:length(graphList)){
		V(graphList[[i]])$vertexattribute <- vertexattribute(graphList[[i]])
	}
}
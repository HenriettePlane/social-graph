# Een grove manier om te kijken hoe zwaar iemand geraakt is
network_vo$treatment <- with(network_vo, ifelse( 
	network_vo$idegree == 0 | network_vo$degree == 0 , 
	NA ,network_vo$idegree / network_vo$degree))

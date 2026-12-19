
network_bcn = function(dist_table, 
			linked_neighbors = 3,
			edge_influence = "linear") {

	# create an empty matrix of the same size as the dist table
	network = matrix(data = 0, 
			nrow = length(dist_table[, 1]), 
			ncol = length(dist_table[1, ]))

	# iterate over the rows of dist matrix to retrieve subsequent nearest neighbors
	for(i in 1: length(dist_table[,1])) {
		# establish a link between two nearest neighbors by assigning 3,
		# 2nd runner-up will get 2, and 3rd runner-up will get 1
		for(k in 1:linked_neighbors) {
			network[i, (order(dist_table[i,])[k+1])] = linked_neighbors - k + 1
		}
	}

	# optionally, apply a transformation function to the links' weights
	if(edge_influence == "quadratic") {
		network = network ^2
	} else if(edge_influence == "log") {
		network = log(network +1)
	}

	colnames(network) = colnames(dist_table)
	rownames(network) = rownames(dist_table)

	return(network)
}


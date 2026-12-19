
network_to_edges = function(network_matrix) {

  # create nodes
  nodes = data.frame(
    Label = rownames(network_matrix)
  )

# divide into groups/classes according to metadata
# NOTE: handling the classes needs to be improved
nodes$Group = as.integer(factor(gsub("_.*", "", nodes$Label)))

# convert to zero-based indicex
nodes$ID = 0:(length(nodes$Label) -1)


  # check symmetry
  is_undirected = isTRUE(all.equal(network_matrix, t(network_matrix)))

  # extract edges
  if(is_undirected) {
    network_matrix[lower.tri(network_matrix, diag = TRUE)] = 0
  }

  edges = as.data.frame(as.table(network_matrix))
  #edges = cbind(edges, "undirected")      # <------ add type: directed/undirected
  colnames(edges) = c("Source", "Target", "Weight")

  # remove zero-weight connections
  edges = subset(edges, Weight > 0)

# save a copy before we transform it further
combined = edges


  # convert to zero-based indices
  edges$Source = as.integer(edges$Source) - 1
  edges$Target = as.integer(edges$Target) - 1


  network_obj = list(nodes = nodes, edges = edges, combined = combined)

  return(network_obj)
}


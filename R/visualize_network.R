visualize_network = function(network_data, ...) {

    if(!requireNamespace("networkD3", quietly = TRUE)) {
        stop(
            "To visualize networks, please install 'networkD3'.",
            call. = FALSE
        )
    }

    nodes = network_data$nodes
    edges = network_data$edges

    networkD3::forceNetwork(
        Links = edges,
        Nodes = nodes,
        Source = "Source",
        Target = "Target",
        Value = "Weight",
        NodeID = "Label",
        Group = "Group",
        opacity = 0.8,
        zoom = TRUE,
        opacityNoHover = TRUE,
        fontFamily = "Helvetica",
        bounded = TRUE,
        charge = -100,
        ...
    )
}

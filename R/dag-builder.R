dag_builder <- function(data, shrink = TRUE) {
  cor <- if (shrink) corpcor::cor.shrink(data) else stats::cor(data)
  pcor <- corpcor::cor2pcor(cor)

  node_names <- names(data)
  nodes <- tibble::tibble(name = node_names, type = "none")
  edges <- tidyr::expand_grid(from = node_names, to = node_names) |>
    tibble::tibble(type = "none")
  graph <- tidygraph::tbl_graph(nodes = nodes, edges = edges, directed = TRUE)

  DAGBuilder(data = data, cor = cor, pcor = pcor, graph = graph)
}

DAGBuilder <- S7::new_class(
  "DAGBuilder",
  properties = list(
    data = S7::class_data.frame,
    cor = S7::class_any,
    pcor = S7::class_any,
    graph = S7::class_any
  )
)

S7::method(print, DAGBuilder) <- function(x) {
  # TODO: prettier print method
  print(x@graph)
  invisible(x)
}

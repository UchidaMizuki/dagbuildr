dag_builder <- function(data, shrink = TRUE) {
  cor <- if (shrink) corpcor::cor.shrink(data) else stats::cor(data)
  pcor <- corpcor::cor2pcor(cor)

  nodes <- tibble::tibble(name = names(data))
  graph <- tidygraph::tbl_graph(nodes = nodes)

  DAGBuilder(
    data = data,
    cor = cor,
    pcor = pcor,
    graph = graph
  )
}

# FIXME: replace with S7::class_matrix when available
class_matrix <- S7::new_S3_class("matrix")
class_shrinkage <- S7::new_S3_class("shrinkage")
class_tbl_graph <- S7::new_S3_class("tbl_graph")

DAGBuilder <- S7::new_class(
  "DAGBuilder",
  properties = list(
    data = S7::class_data.frame,
    cor = S7::new_union(class_matrix, class_shrinkage),
    pcor = class_matrix,
    graph = class_tbl_graph
  )
)

S7::method(print, DAGBuilder) <- function(x) {
  # TODO: prettier print method
  print(x@graph)
  invisible(x)
}

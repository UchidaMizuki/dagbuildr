dag_builder <- function(data, shrink = TRUE) {
  cor <- if (shrink) corpcor::cor.shrink(data) else stats::cor(data)
  pcor <- corpcor::cor2pcor(cor)

  DAGBuilder(
    data = data,
    pcor = pcor
  )
}

DAGBuilder <- S7::new_class(
  "DAGBuilder",
  properties = list(
    data = S7::class_data.frame,
    # FIXME: replace with S7::class_matrix when available
    pcor = S7::new_S3_class(
      "matrix",
      constructor = \(.data = matrix()) {
        as.matrix(.data)
      }
    ),
    graph = S7::new_S3_class(
      "tbl_graph",
      constructor = \(.data = data.frame()) {
        tidygraph::as_tbl_graph(.data)
      }
    )
  )
)

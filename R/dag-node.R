dag_node_types <- c("none", "exposure", "outcome", "latent")

dag_nodes <- function(dag) {
  dag@graph |>
    tidygraph::activate("nodes") |>
    tibble::as_tibble()
}

dag_node_set <- function(dag, name, type, ...) {
  type <- rlang::arg_match(type, dag_node_types, multiple = TRUE)
  nodes <- tibble::tibble(name = name, type = type, ...)

  dag@graph <- dag@graph |>
    tidygraph::activate("nodes") |>
    dplyr::anti_join(nodes, by = "name") |>
    tidygraph::bind_nodes(nodes)
  dag
}

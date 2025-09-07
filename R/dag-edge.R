dag_edge_types <- c(
  "none",
  "fixed",
  "blocked",
  "directed",
  "undirected",
  "bidirected",
  "partially_directed"
)

dag_edges <- function(dag) {
  dag@graph |>
    tidygraph::activate("edges") |>
    dplyr::mutate(
      name_from = tidygraph::.N()$name[.data$from],
      name_to = tidygraph::.N()$name[.data$to]
    ) |>
    tibble::as_tibble() |>
    dplyr::select(!c("from", "to")) |>
    dplyr::relocate("name_from", "name_to") |>
    dplyr::rename(from = "name_from", to = "name_to")
}

dag_edge_set <- function(dag, from, to, type, ...) {
  type <- rlang::arg_match(type, dag_edge_types, multiple = TRUE)

  node_names <- dag_nodes(dag)$name
  from <- vctrs::vec_as_location(from, length(node_names), node_names)
  to <- vctrs::vec_as_location(to, length(node_names), node_names)

  edges <- tibble::tibble(from = from, to = to, type = type, ...)

  dag@graph <- dag@graph |>
    tidygraph::activate("edges") |>
    dplyr::anti_join(edges, by = c("from", "to")) |>
    tidygraph::bind_edges(edges) |>
    tidygraph::activate("nodes")
  dag
}

dag_edge_fix <- function(dag, from, to) {
  dag |>
    dag_edge_set(from, to, type = "fixed") |>
    dag_edge_set(to, from, type = "fixed")
}

dag_edge_block <- function(dag, from, to) {
  dag |>
    dag_edge_set(from, to, type = "blocked") |>
    dag_edge_set(to, from, type = "blocked")
}

dag_edge_discover_skeleton <- function(
  dag,
  alpha,
  indepTest = pcalg::gaussCItest,
  ...
) {
  alpha <- vctrs::vec_cast(alpha, double())

  # TODO: fixed and blocked edges
  suffStat <- dag_edge_discover_skeleton_suffStat(dag, {{ indepTest }})
  labels <- dag_nodes(dag)$name
  fixedGaps <- dag@graph |>
    tidygraph::activate("edges") |>
    dplyr::filter(.data$type == "blocked") |>
    igraph::as_adjacency_matrix(sparse = FALSE)
  fixedEdges <- dag@graph |>
    tidygraph::activate("edges") |>
    dplyr::filter(.data$type == "fixed") |>
    igraph::as_adjacency_matrix(sparse = FALSE)

  skeleton <- pcalg::skeleton(
    suffStat = suffStat,
    indepTest = indepTest,
    alpha = alpha,
    labels = labels,
    fixedGaps = fixedGaps,
    fixedEdges = fixedEdges,
    ...
  )

  edges <- tidygraph::as_tbl_graph(skeleton@graph) |>
    tidygraph::activate("edges") |>
    tibble::as_tibble()
  dag <- dag_edge_set(dag, edges$from, edges$to, type = "undirected")

  sepset <- skeleton@sepset
  dag@graph <- dag@graph |>
    tidygraph::activate("edges") |>
    dplyr::mutate(
      sepset = purrr::map2(
        .data$from,
        .data$to,
        \(from, to) sepset[[from]][[to]]
      )
    ) |>
    tidygraph::activate("nodes")
  dag
}

dag_edge_discover_skeleton_suffStat <- function(dag, indepTest) {
  indepTest <- rlang::as_label(rlang::enexpr(indepTest))
  switch(
    indepTest,
    "pcalg::gaussCItest" = {
      C <- dag_cor(dag)
      n <- nrow(dag@data)
      list(C = C, n = n)
    },
    cli::cli_abort("Unknown independence test: {.val {indepTest}}.")
  )
}

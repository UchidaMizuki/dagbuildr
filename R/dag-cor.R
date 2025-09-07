dag_cor <- function(dag) {
  data_names <- names(dag@data)
  location <- vctrs::vec_as_location(
    dag_nodes(dag)$name,
    length(data_names),
    data_names
  )
  dag@cor[location, location, drop = FALSE]
}

dag_pcor <- function(dag) {
  data_names <- names(dag@data)
  location <- vctrs::vec_as_location(
    dag_nodes(dag)$name,
    length(data_names),
    data_names
  )
  dag@pcor[location, location, drop = FALSE]
}

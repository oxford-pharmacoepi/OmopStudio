read_table <- function(nm) {
  tbl(con, Id(schema, nm))
}
read_tables <- function() {
  c("data_source", "id_counters", "permissions", "users") |>
    set_names() |>
    map(read_table)
}
prefix <- function(type) {
  switch (type,
    "data_source" = "ds",
    "cohort" = "ch",
    "analysis" = "an",
    "codelist" = "cd"
  )
}
update_counter <- function(type, id) {
  dbExecute(
    conn = con,
    statement = paste0(
      "UPDATE ", schema, ".id_counters\nSET next_value = ", id,
      "\nWHERE element_type = '", type, "';"
    )
  )
  invisible(TRUE)
}
get_id <- function(type) {
  id <- read_table("id_counters") |>
    filter(.data$element_type == .env$type) |>
    pull("next_value") |>
    as.integer()
  update_counter(type, id+1)
  sprintf("%s-%05i", prefix(type), id)
}
reset_counters <- function() {
  c("data_source", "cohort", "analysis", "codelist") |>
    map(\(x) update_counter(x, id = 1))
}
id <- function(element) {
  paste0(element, "_id")
}
visible_element <- function(user, element) {
  owned <- db[[element]] |>
    filter(.data$owner_id == .env$user) |>
    pull(!!id(element))
  shared_read <- db$permissions |>
    filter(
      .data$user_id == .env$user &
        .data$element == .env$element &
        .data$permission == "read"
    ) |>
    pull("element_id")
  shared_write <- db$permissions |>
    filter(
      .data$user_id == .env$user &
        .data$element == .env$element &
        .data$permission == "write"
    ) |>
    pull("element_id")
  public_read <- db[[element]] |>
    filter(
      .data$owner_id != .env$user &
        .data$visibility == "public_read"
    ) |>
    pull(!!id(element))
  public_write <- db[[element]] |>
    filter(
      .data$owner_id != .env$user &
        .data$visibility == "public_write"
    ) |>
    pull(!!id(element))

  shared_write <- setdiff(shared_write, owned)
  public_write <- setdiff(public_write, c(owned, shared_write))
  shared_read <- setdiff(shared_read, c(owned, shared_write, public_write))
  public_read <- setdiff(
    public_read,
    c(owned, shared_write, public_write, shared_read)
  )

  list(
    owned = owned,
    shared_read = shared_read,
    shared_write = shared_write,
    public_read = public_read,
    public_write = public_write
  )
}

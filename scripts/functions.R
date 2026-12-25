read_table <- function(nm) {
  tbl(con, Id(schema, nm))
}
read_tables <- function() {
  c("elements", "counter", "permissions", "users") |>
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
type_from_id <- function(id) {
  if (startsWith(id, "ds")) {
    "data_source"
  } else if (startsWith(id, "ch")) {
    "cohort"
  } else if (startsWith(id, "an")) {
    "analysis"
  } else if (startsWith(id, "cd")) {
    "codelist"
  } else {
    NA_character_
  }
}
update_counter <- function(type, num) {
  dbExecute(
    conn = con,
    statement = paste0(
      "UPDATE ", schema, ".counter ",
      "SET next_value = $1 WHERE element_type = $2"
    ),
    params = list(num, type)
  )
  invisible(TRUE)
}
get_id <- function(type) {
  id <- dbGetQuery(
    conn = con,
    statement = paste0(
      "UPDATE ", schema, ".counter ",
      "SET next_value = next_value + 1 ",
      "WHERE element_type = $1 ",
      "RETURNING next_value - 1 AS allocated_id"
    ),
    params = list(type)
  ) |>
    pull("allocated_id") |>
    as.integer()

  sprintf("%s-%05i", prefix(type), id)
}
reset_counters <- function() {
  c("data_source", "cohort", "analysis", "codelist") |>
    map(\(x) update_counter(x, num = 1))
}
visible_element <- function(user, type) {
  owned <- db$elements |>
    filter(.data$owner_id == .env$user) |>
    pull("element_id")
  shared_read <- db$permissions |>
    filter(
      .data$user_id == .env$user &
        .data$element_type == .env$type &
        .data$permission == "read"
    ) |>
    pull("element_id")
  shared_write <- db$permissions |>
    filter(
      .data$user_id == .env$user &
        .data$element_type == .env$type &
        .data$permission == "write"
    ) |>
    pull("element_id")
  public_read <- db$elements |>
    filter(
      .data$owner_id != .env$user &
        .data$visibility == "public_read"
    ) |>
    pull("element_id")
  public_write <- db$elements |>
    filter(
      .data$owner_id != .env$user &
        .data$visibility == "public_write"
    ) |>
    pull("element_id")

  shared_write <- setdiff(shared_write, owned)
  public_write <- setdiff(public_write, c(owned, shared_write))
  shared_read <- setdiff(shared_read, c(owned, shared_write, public_write))
  public_read <- setdiff(public_read, c(owned, shared_write, public_write, shared_read))

  list(
    owned = owned,
    shared_read = shared_read,
    shared_write = shared_write,
    public_read = public_read,
    public_write = public_write
  )
}
create_element <- function(type, id, name, owner_id, visibility) {
  dbExecute(
    conn = con,
    statement = paste0(
      "INSERT INTO ", schema, ".elements ",
      "(element_type, element_id, name, owner_id, created_at, updated_at, visibility) ",
      "VALUES ($1, $2, $3, $4, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, $5)"
    ),
    params = list(type, id, name, owner_id, visibility)
  )
}
save_element <- function(x, type, id, user, name, visibility) {
  if (is.null(id)) {
    id <- get_id(type = type)
  }
  path <- here("storage", type, paste0(id, ".json"))

  # export
  write_json(x = x, path = path)

  # updated time (and name)
  exists <- element_exists(id)
  if (exists) {
    if (is.null(name)) {
      dbExecute(
        conn = con,
        statement = paste0(
          "UPDATE ", schema, ".elements ",
          "SET updated_at = CURRENT_TIMESTAMP ",
          "WHERE element_id = $1"
        ),
        params = list(id)
      )
    } else {
      dbExecute(
        conn = con,
        statement = paste0(
          "UPDATE ", schema, ".elements ",
          "SET name = $2, updated_at = CURRENT_TIMESTAMP ",
          "WHERE element_id = $1"
        ),
        params = list(id, name)
      )
    }
  } else {
    create_element(
      type = type,
      id = id,
      name = name,
      owner_id = user,
      visibility = visibility
    )
  }
}
element_data <- function(id) {
  db$elements |>
    filter(.data$element_id == .env$id) |>
    collect()
}
element_exists <- function(id) {
  nrow(element_data(id)) == 1
}

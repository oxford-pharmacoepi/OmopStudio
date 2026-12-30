# Database connection, storage paths, element IDs and persistence.
connection <- function() {
  dbConnect(
    Postgres(),
    dbname = "omop_studio",
    host = "127.0.0.1",
    port = 5432L,
    connect_timeout = 5L,
    user = Sys.getenv("PGUSER"),
    password = Sys.getenv("PGPASSWORD")
  )
}

db_name <- function(table) {
  dbQuoteIdentifier(con, Id(schema = schema, table = table))
}

read_table <- function(nm) {
  tbl(con, Id(schema, nm))
}

read_tables <- function() {
  c("elements", "counter", "permissions", "users") |>
    set_names() |>
    map(read_table)
}

register_hds_user <- function(user, username) {
    dbExecute(
        con,
        paste(
            "INSERT INTO", db_name("users"), "AS account",
            "(user_id, user_name, user_role, created_at, updated_at)",
            "VALUES ($1, $2, 'user', CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)",
            "ON CONFLICT (user_id) DO UPDATE",
            "SET user_name = EXCLUDED.user_name, updated_at = CURRENT_TIMESTAMP",
            "WHERE account.user_name IS DISTINCT FROM EXCLUDED.user_name"
        ),
        params = list(user, username)
    )
}

element_path <- function(type, id) {
    file.path(storage_dir, type, paste0(id, ".json"))
}

prefix <- function(type) {
  switch (type,
    "data_source" = "ds",
    "cohort" = "ch",
    "analysis" = "an",
    "study" = "st",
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
  } else if (startsWith(id, "st")) {
    "study"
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
      "UPDATE ", db_name("counter"), " ",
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
      "UPDATE ", db_name(table = "counter"), " ",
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

create_element <- function(type, id, name, owner_id, visibility) {
  dbExecute(
    conn = con,
    statement = paste(
      "INSERT INTO", db_name(table = "elements"),
      "(element_type, element_id, name, owner_id, created_at, updated_at, visibility)",
      "VALUES ($1, $2, $3, $4, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, $5)"
    ),
    params = list(type, id, name, owner_id, visibility)
  )
}

update_element <- function(type, id, user, name, visibility = NULL) {
  require_element_access(type, id, user, c("owner", "write"), lock = "UPDATE")
  dbExecute(
    conn = con,
    statement = paste(
      "UPDATE", db_name(table = "elements"), "AS element",
      "SET name = COALESCE($1, element.name), updated_at = CURRENT_TIMESTAMP,",
      "visibility = CASE WHEN element.owner_id = $4",
      "THEN COALESCE($5, element.visibility) ELSE element.visibility END",
      "WHERE element.element_type = $2 AND element.element_id = $3"
    ),
    params = list(name %||% NA_character_, type, id, user, visibility %||% NA_character_)
  )
}

save_element <- function(x, type, id, user, name, visibility) {
  allocate_id <- is.null(id)
  if (allocate_id) {
    id <- get_id(type = type)
  }
  path <- element_path(type, id)
  directory <- dirname(path)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE, mode = "0700")
  staged_path <- tempfile(tmpdir = directory)
  backup_path <- tempfile(tmpdir = directory, fileext = ".backup")
  on.exit(unlink(staged_path), add = TRUE)

  write_json(x = x, path = staged_path, digits = if (type == "cohort") 17L else 4L)
  if (!Sys.chmod(staged_path, mode = "0600")) {
    cli_abort("Could not set private permissions on the element file.")
  }

  published <- FALSE
  committed <- FALSE
  on.exit({
    if (published && !committed) {
      if (allocate_id) {
        unlink(path)
      } else {
        file.rename(backup_path, path)
      }
    } else {
      unlink(backup_path)
    }
  }, add = TRUE)

  dbWithTransaction(con, {
    dbExecute(con, "SET TRANSACTION ISOLATION LEVEL READ COMMITTED")
    if (allocate_id) {
      create_element(type = type, id = id, name = name, owner_id = user, visibility = visibility)
      # Publish without replacing any file already associated with the ID.
      if (!suppressWarnings(file.link(staged_path, path))) {
        cli_abort("Could not publish the element file.")
      }
    } else {
      update_element(type = type, id = id, user = user, name = name, visibility = visibility)
      if (!suppressWarnings(file.link(path, backup_path)) || !file.rename(staged_path, path)) {
        cli_abort("Could not replace the element file.")
      }
    }
    published <- TRUE
  })
  committed <- TRUE
  invisible(id)
}

delete_element <- function(type, id, user) {
  path <- element_path(type, id)
  staged_path <- tempfile(".delete-", tmpdir = dirname(path))
  restore_file <- FALSE
  on.exit({
    if (restore_file) file.rename(staged_path, path)
  })

  dbWithTransaction(con, {
    dbExecute(con, "SET TRANSACTION ISOLATION LEVEL READ COMMITTED")
    require_element_access(type, id, user, "owner", lock = "UPDATE")

    dbExecute(
      con,
      paste("DELETE FROM", db_name(table = "permissions"), "WHERE element_type = $1 AND element_id = $2"),
      params = list(type, id)
    )
    dbExecute(
      con,
      paste("DELETE FROM", db_name(table = "elements"), "WHERE element_type = $1 AND element_id = $2 AND owner_id = $3"),
      params = list(type, id, user)
    )

    if (file.exists(path)) {
      if (!file.rename(path, staged_path)) {
        cli_abort("Could not remove the saved element file.")
      }
      restore_file <- TRUE
    }
  })

  restore_file <- FALSE
  if (unlink(staged_path) != 0L) {
    cli_abort("The element record was deleted, but the saved file could not be removed.")
  }
  invisible(id)
}

element_data <- function(id) {
  db$elements |>
    filter(.data$element_id == .env$id) |>
    collect()
}

element_exists <- function(id) {
  nrow(element_data(id)) == 1
}

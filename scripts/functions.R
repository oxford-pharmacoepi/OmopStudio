
# data source schema
data_source_schema <- list(
  administrative_details = c(
    "dataSourceName", "dataSourceAcronym", "dataSourceWebsite",
    "hmaEmaCatalogue", "mainReferences"
  ),
  data_collection = c(
    "geography", "population", "healthcareSettingTypeOfData",
    "dataCollectionProcess", "generalRepresentativeness", "dataSourceCoding",
    "sourceQualityControl", "linkage", "mortality", "sourceLimitations"
  ),
  omop_standardisation = c(
    "omopMapping", "omopQualityControl"
  )
)

data_source_form <- function() {
  section_labels <- c(
    administrative_details = "Administrative details",
    data_collection = "Data collection",
    omop_standardisation = "OMOP standardisation"
  )
  field_labels <- c(
    dataSourceName = "Data source name",
    dataSourceAcronym = "Data source acronym",
    dataSourceWebsite = "Data source website",
    hmaEmaCatalogue = "HMA–EMA catalogue",
    mainReferences = "Main references",
    geography = "Geography",
    population = "Population",
    healthcareSettingTypeOfData = "Healthcare setting and type of data",
    dataCollectionProcess = "Data collection process",
    generalRepresentativeness = "General representativeness",
    dataSourceCoding = "Data source coding",
    sourceQualityControl = "Source quality control",
    linkage = "Linkage",
    mortality = "Mortality",
    sourceLimitations = "Source limitations",
    omopMapping = "OMOP mapping",
    omopQualityControl = "OMOP quality control"
  )
  single_line_fields <- c(
    "dataSourceName", "dataSourceAcronym", "dataSourceWebsite", "hmaEmaCatalogue"
  )
  compulsory_fields <- c("dataSourceName", "dataSourceAcronym")

  imap(data_source_schema, \(fields, section) {
    heading_id <- paste0("new_source_", section)
    tags$section(
      class = "studio-source-form-section",
      `aria-labelledby` = heading_id,
      tags$h2(id = heading_id, section_labels[[section]]),
      if (any(fields %in% compulsory_fields)) {
        tags$div(class = "small text-muted mb-3", "Fields marked with * are compulsory.")
      },
      tags$div(
        class = "studio-source-form-fields",
        map(fields, \(field) {
          label <- field_labels[[field]]
          if (field %in% single_line_fields) {
            compulsory <- field %in% compulsory_fields
            if (compulsory) label <- paste(label, "*")
            control <- textInput(field, label, width = "100%")
            if (compulsory) {
              control <- htmltools::tagQuery(control)$find("input")$
                addAttrs(required = NA)$allTags()
            }
            control
          } else {
            textAreaInput(field, label, width = "100%", rows = 3, resize = "vertical")
          }
        })
      )
    )
  })
}

connection <- function() {
  dbConnect(
    Postgres(),
    dbname = "omop_studio",
    host = "127.0.0.1",
    port = 5432L,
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
visible_element <- function(user, type) {
  elements <- db$elements |>
    filter(.data$element_type == .env$type)
  owned <- elements |>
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
  public_read <- elements |>
    filter(
      .data$owner_id != .env$user &
        .data$visibility == "public_read"
    ) |>
    pull("element_id")
  public_write <- elements |>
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
    statement = paste(
      "INSERT INTO", db_name(table = "elements"),
      "(element_type, element_id, name, owner_id, created_at, updated_at, visibility)",
      "VALUES ($1, $2, $3, $4, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, $5)"
    ),
    params = list(type, id, name, owner_id, visibility)
  )
}
save_element <- function(x, type, id, user, name, visibility) {
  allocate_id <- is.null(id)
  if (allocate_id) {
    id <- get_id(type = type)
  }
  path <- here("storage", type, paste0(id, ".json"))

  if (allocate_id || !element_exists(id)) {
    directory <- dirname(path)
    dir.create(directory, recursive = TRUE, showWarnings = FALSE, mode = "0700")
    staged_path <- tempfile(tmpdir = directory)
    on.exit(unlink(staged_path), add = TRUE)

    write_json(x = x, path = staged_path)
    if (!Sys.chmod(staged_path, mode = "0600")) {
      cli_abort("Could not set private permissions on the element file.")
    }

    published <- FALSE
    committed <- FALSE
    on.exit({
      if (published && !committed) unlink(path)
    }, add = TRUE)

    dbWithTransaction(con, {
      create_element(type = type, id = id, name = name, owner_id = user, visibility = visibility)
      # Publish without replacing any file already associated with the ID.
      if (!suppressWarnings(file.link(staged_path, path))) {
        cli_abort("Could not publish the element file.")
      }
      published <- TRUE
    })
    committed <- TRUE
    return(invisible(id))
  }

  # export
  write_json(x = x, path = path)

  # updated time (and name)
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
}
element_data <- function(id) {
  db$elements |>
    filter(.data$element_id == .env$id) |>
    collect()
}
element_exists <- function(id) {
  nrow(element_data(id)) == 1
}

data_source_action <- function(label, glyph, available, class, source_id = NULL) {
  if (available) {
    tags$button(
      type = "button",
      class = paste("btn btn-sm", class),
      title = label,
      `aria-label` = label,
      `data-source-id` = source_id,
      onclick = if (identical(label, "Edit")) {
        "Shiny.setInputValue('edit_data_source_id', this.dataset.sourceId, {priority: 'event'});"
      },
      icon(glyph)
    )
  } else {
    tags$span(class = "studio-action-placeholder", `aria-hidden` = "true")
  }
}

data_source_row <- function(name, id, access) {
  tags$li(
    class = "studio-source-row",
    tags$span(class = "studio-source-name", name),
    tags$div(
      class = "studio-source-actions",
      data_source_action(
        "Edit",
        "pen-to-square",
        access %in% c("owned", "shared_write", "public_write"),
        "btn-outline-secondary",
        source_id = id
      ),
      data_source_action("Copy", "copy", TRUE, "btn-outline-secondary"),
      data_source_action("Delete", "xmark", access == "owned", "btn-outline-danger"),
      data_source_action("Export", "download", TRUE, "btn-outline-secondary"),
      data_source_action("Share", "arrow-up-from-bracket", access == "owned", "btn-outline-secondary")
    )
  )
}

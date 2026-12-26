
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

visibility_options <- c(
  private = "Private",
  public_read = "Public read",
  public_write = "Public write"
)

data_source_form <- function(source = list()) {
  values <- list_flatten(source, name_spec = "{inner}")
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
          key <- tolower(gsub("([a-z])([A-Z])", "\\1_\\2", field))
          value <- coalesce(as.character(values[[key]] %||% ""), "")
          if (field %in% single_line_fields) {
            compulsory <- field %in% compulsory_fields
            if (compulsory) label <- paste(label, "*")
            control <- textInput(field, label, value = value, width = "100%")
            if (compulsory) {
              control <- htmltools::tagQuery(control)$find("input")$
                addAttrs(required = NA)$allTags()
            }
            control
          } else {
            textAreaInput(field, label, value = value, width = "100%", rows = 3, resize = "vertical")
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

import_codelist <- function(path, filename, vocabulary) {
  # to respect naming
  pth <- file.path(tempdir(), uniqueId())
  file <- file.path(pth, filename)
  dir.create(path = pth)
  file.copy(from = path, to = file)

  # import concepts
  x <- importConceptSetExpression(path = file) |>
    # needed because CodelistGenerator::asCodelistWithDetails.concept_set_expression
    # does not exist yet
    asCodelist() |>
    asCodelistWithDetails(cdm = vocabulary)

  # delete temporary file
  unlink(x = pth, recursive = TRUE)

  return(x)
}

read_codelist_upload <- function(path, filename) {
  # in the future we can have multiple vocabularies
  vocabulary <- cdmFromCon(
    con = con,
    cdmSchema = "vocabulary_delphi",
    writeSchema = schema,
    writePrefix = "vocab_",
    .softValidation = TRUE
  )

  filename <- basename(filename)

  # read all codelist
  map2(path, filename, \(path, filename) import_codelist(path, filename, vocabulary)) |>
    bind()
}

cohort_json_vector <- function(x, infinity = FALSE) {
  as.list(x) |>
    map(\(value) {
      if (infinity && is_string(value) && value %in% c("Inf", "-Inf")) {
        as.numeric(value)
      } else {
        value %||% NA
      }
    }) |>
    list_c()
}

cohort_json_fields <- function(x) {
  imap(x, \(value, field) {
    switch(
      field,
      age_group = map(value, cohort_json_vector, infinity = TRUE),
      cohort_date_range = as.character(cohort_json_vector(value)),
      sex = cohort_json_vector(value) %||% character(),
      cohort_json_vector(value, infinity = field %in% c("time_at_risk", "age_range", "days_prior_observation"))
    )
  })
}

read_cohort <- function(path) {
  x <- read_json(path)
  if (!is.list(x) || length(x) != 1L || is.null(names(x))) {
    cli_abort("Choose a JSON file containing one named OmopSap cohort.")
  }

  x |>
    map(\(cohort) {
      cohort$base_cohort <- cohort_json_fields(cohort$base_cohort)
      cohort$inclusions <- map(cohort$inclusions, cohort_json_fields)
      cohort
    }) |>
    OmopSap::newSapCohort()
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
visible_element_rows <- function(type, access) {
  ids <- unlist(access, use.names = FALSE)
  db$elements |>
    filter(.data$element_type == .env$type, .data$element_id %in% .env$ids) |>
    select("element_id", "name", "visibility") |>
    collect()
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
  rows_updated <- dbExecute(
    conn = con,
    statement = paste(
      "UPDATE", db_name(table = "elements"), "AS element",
      "SET name = COALESCE($1, element.name), updated_at = CURRENT_TIMESTAMP,",
      "visibility = CASE WHEN element.owner_id = $4",
      "THEN COALESCE($5, element.visibility) ELSE element.visibility END",
      "WHERE element.element_type = $2 AND element.element_id = $3",
      "AND (element.owner_id = $4 OR element.visibility = 'public_write' OR EXISTS (",
      "SELECT 1 FROM", db_name(table = "permissions"), "AS access_grant",
      "WHERE access_grant.element_type = element.element_type AND access_grant.element_id = element.element_id",
      "AND access_grant.user_id = $4 AND access_grant.permission = 'write'))"
    ),
    params = list(name %||% NA_character_, type, id, user, visibility %||% NA_character_)
  )
  if (rows_updated == 0L) {
    cli_abort("The element is unavailable or you do not have permission to edit it.")
  }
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
    owned <- dbGetQuery(
      con,
      paste(
        "SELECT 1 FROM", db_name(table = "elements"),
        "WHERE element_type = $1 AND element_id = $2 AND owner_id = $3 FOR UPDATE"
      ),
      params = list(type, id, user)
    )
    if (nrow(owned) == 0L) {
      cli_abort("Only the owner can delete this element.")
    }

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

element_action <- function(label, glyph, available, class, id, type) {
  if (available) {
    tags$button(
      type = "button",
      class = paste("btn btn-sm", class),
      title = label,
      `aria-label` = label,
      `data-source-id` = id,
      onclick = paste0(
        "Shiny.setInputValue('", tolower(label), "_", type,
        "_id', this.dataset.sourceId, {priority: 'event'});"
      ),
      icon(glyph)
    )
  } else {
    tags$span(class = "studio-action-placeholder", `aria-hidden` = "true")
  }
}

element_row <- function(name, id, access, visibility, type) {
  visibility_label <- visibility_options[[visibility]]
  tags$li(
    class = "studio-source-row",
    tags$span(
      class = "studio-source-name",
      tags$span(
        class = paste("studio-source-visibility", paste0("studio-visibility-", visibility)),
        role = "img",
        title = visibility_label,
        `aria-label` = visibility_label,
        icon(switch(visibility, private = "lock", public_read = "eye", public_write = "pen"))
      ),
      tags$span(name)
    ),
    tags$div(
      class = "studio-source-actions",
      if (type %in% c("data_source", "cohort")) {
        element_action("Edit", "pen-to-square", access %in% c("owned", "shared_write", "public_write"), "btn-outline-secondary", id, type)
      },
      element_action("Copy", "copy", TRUE, "btn-outline-secondary", id, type),
      element_action("Delete", "xmark", access == "owned", "btn-outline-danger", id, type),
      if (type %in% c("data_source", "cohort")) {
        downloadLink(
          paste0("export_", type, "_", id),
          label = icon("download"),
          class = "btn btn-sm btn-outline-secondary",
          title = "Export",
          `aria-label` = "Export"
        )
      }
    )
  )
}

element_sections <- function(elements, access, type) {
  section_names <- c(
    owned = "Owned by me",
    shared_write = "Shared with write access",
    public_write = "Public with write access",
    shared_read = "Shared with read access",
    public_read = "Public with read access"
  )
  element_label <- switch(type, codelist = "codelists", cohort = "cohorts", "data sources")

  imap(section_names, \(title, access_type) {
    ids <- access[[access_type]]
    rows <- filter(elements, .data$element_id %in% .env$ids)

    tags$details(
      class = "studio-source-group",
      open = if (access_type == "owned") "open" else NULL,
      tags$summary(
        tags$span(class = "studio-section-title", title),
        tags$span(class = "studio-section-count", paste0("(", nrow(rows), ")"))
      ),
      if (nrow(rows) == 0) {
        tags$p(class = "studio-empty-state", paste0("No ", element_label, " in this section."))
      } else {
        tags$ul(
          class = "studio-source-list",
          pmap(
            list(rows$name, rows$element_id, rows$visibility),
            \(name, id, visibility) element_row(name, id, access_type, visibility, type)
          )
        )
      }
    )
  })
}

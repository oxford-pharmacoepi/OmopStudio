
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

data_source_form <- function(source = list(), prefix = "") {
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
    heading_id <- paste0(prefix, "new_source_", section)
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
          id <- paste0(prefix, field)
          label <- field_labels[[field]]
          key <- tolower(gsub("([a-z])([A-Z])", "\\1_\\2", field))
          value <- coalesce(as.character(values[[key]] %||% ""), "")
          if (field %in% single_line_fields) {
            compulsory <- field %in% compulsory_fields
            if (compulsory) label <- paste(label, "*")
            control <- textInput(id, label, value = value, width = "100%")
            if (compulsory) {
              control <- htmltools::tagQuery(control)$find("input")$
                addAttrs(required = NA)$allTags()
            }
            control
          } else {
            textAreaInput(id, label, value = value, width = "100%", rows = 3, resize = "vertical")
          }
        })
      )
    )
  })
}

data_source_arguments <- function(input, prefix = "") {
  data_source_schema |>
    unlist(use.names = FALSE) |>
    set_names() |>
    map(\(field) {
      value <- trimws(input[[paste0(prefix, field)]] %||% "")
      if (isTRUE(nzchar(value, keepNA = TRUE))) value else NULL
    })
}

read_data_sources <- function(path) {
  sources <- read_json(path, simplifyVector = TRUE)
  if (!is.list(sources) || !length(sources)) cli_abort("Choose a data source JSON file.")
  sources <- map_depth(sources, 3L, \(value) if (identical(value, NA)) NA_character_ else value)
  OmopSap::newSapDataSource(sources)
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

codelist_vocabulary <- function() {
  cdmFromCon(
    con = con,
    cdmSchema = "vocabulary_delphi",
    writeSchema = schema,
    writePrefix = "vocab_",
    .softValidation = TRUE
  )
}

read_codelist_upload <- function(path, filename) {
  vocabulary <- codelist_vocabulary()
  filename <- basename(filename)

  # read all codelist
  map2(path, filename, \(path, filename) import_codelist(path, filename, vocabulary)) |>
    bind()
}

codelist_concept_ids <- function(ids) {
  integers <- suppressWarnings(as.integer(ids))
  if (!length(ids) || anyNA(integers) || any(integers <= 0L) || !all(grepl("^[0-9]+$", ids))) {
    cli_abort("Enter positive whole-number OMOP concept IDs.")
  }
  integers
}

parse_codelist_ids <- function(text) {
  if (!is_string(text) || !nzchar(trimws(text))) cli_abort("Enter the concept IDs.")
  ids <- trimws(strsplit(text, "[,[:space:]]+")[[1L]])
  sort(unique(codelist_concept_ids(ids[nzchar(ids)])))
}

edit_codelist_codes <- function(codes, text) {
  if (identical(text, paste(codes$concept_id, collapse = "\n"))) return(codes)
  ids <- parse_codelist_ids(text)
  added <- setdiff(ids, codes$concept_id)
  codes <- filter(codes, .data$concept_id %in% .env$ids)
  if (length(added)) {
    details <- asCodelistWithDetails(newCodelist(list(codes = added)), cdm = codelist_vocabulary())[[1L]]
    missing <- setdiff(added, details$concept_id[!is.na(details$concept_name)])
    if (length(missing)) cli_abort("These concept IDs are unavailable in the vocabulary: {missing}.")
    codes <- bind_rows(codes, details)
  }
  arrange(codes, .data$concept_id)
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

read_cohort <- function(path, multiple = FALSE) {
  x <- read_json(path)
  if (!is.list(x) || !length(x) || (!multiple && length(x) != 1L) || is.null(names(x))) {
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
      tags$span(
        name,
        if (type == "study" && access %in% c("shared_read", "shared_write")) {
          tags$small(class = "d-block text-muted", element_share_labels[[sub("^shared_", "", access)]])
        }
      )
    ),
    tags$div(
      class = "studio-source-actions",
      if (type != "study") {
        element_action("View", "eye", TRUE, "btn-outline-secondary", id, type)
      },
      if (type != "study" || access != "shared_read") {
        element_action("Edit", "pen-to-square", access %in% c("owned", "shared_write", "public_write"), "btn-outline-secondary", id, type)
      },
      if (type != "study" || access == "owned") {
        element_action("Copy", "copy", TRUE, "btn-outline-secondary", id, type)
      },
      if (type != "study") {
        element_action("Delete", "xmark", access == "owned", "btn-outline-danger", id, type)
      },
      if (type == "study") {
        element_action("Review", "clipboard-check", TRUE, "btn-outline-secondary", id, type)
      },
      if (access == "owned") {
        element_action("Share", "user-plus", TRUE, "btn-outline-secondary", id, type)
      },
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

element_sections <- function(elements, type) {
  section_names <- c(
    owned = "Owned by me",
    shared_write = "Shared with write access",
    public_write = "Public with write access",
    shared_read = "Shared with read access",
    public_read = "Public with read access"
  )
  element_label <- switch(type, codelist = "codelists", cohort = "cohorts", "data sources")

  imap(section_names, \(title, access_type) {
    rows <- filter(elements, .data$access == .env$access_type)

    tags$details(
      class = "studio-source-group",
      open = if (access_type == "owned" || (nrow(rows) && startsWith(access_type, "shared_"))) "open" else NULL,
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

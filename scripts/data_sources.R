# Data source schema and form helpers.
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

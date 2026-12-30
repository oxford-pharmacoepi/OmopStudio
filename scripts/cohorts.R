# Cohort JSON helpers, form schema, fields, and controls.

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

cohort_schema <- c("cohort", "cohort_inclusion") |>
  set_names() |>
  map(\(component) {
    if ("sapSchemaInfo" %in% getNamespaceExports("OmopSap")) {
      types <- OmopSap::sapSchemaInfo(component)
      fields <- types$type_id |>
        set_names() |>
        map(\(type) {
          OmopSap::sapSchemaInfo(component, type) |>
            filter(!.data$argument %in% c("cohort_type", "inclusion_type"))
        })
      choices <- set_names(types$type_id, types$label)
    } else {
      types <- suppressMessages(OmopSap::sapTypeInfo(component))
      fields <- types$type |>
        set_names() |>
        map(\(type) {
          suppressMessages(OmopSap::sapTypeInfo(component, type)) |>
            mutate(
              argument = tolower(gsub("([a-z])([A-Z])", "\\1_\\2", .data$argument)),
              required = is.na(.data$default),
              # The installed OmopSap schema supplies these default expressions.
              default_value = map(.data$default, \(value) {
                if (!is.na(value)) eval(str2lang(value), envir = baseenv())
              })
            )
        })
      choices <- set_names(types$type, types$label)
    }
    list(choices = choices, fields = fields)
  })

cohort_type_choices <- function(component) {
  cohort_schema[[component]]$choices
}

cohort_fields <- function(component, type) {
  cohort_schema[[component]]$fields[[type]]
}

cohort_field_choices <- function(type, cohort_choices, codelist_choices) {
  switch (type,
    cohort_name = cohort_choices,
    codelist_name = codelist_choices,
    sex = c("Both", "Female", "Male"),
    sex1 = c("Female", "Male"),
    cohort_exit = c("Event end date" = "event_end_date", "Event start date" = "event_start_date"),
    cohort_overlap = c("Merge" = "merge", "Extend" = "extend")
  )
}

cohort_field_controls <- function(fields, values = list(), prefix,
                                  cohort_choices = NULL, codelist_choices = NULL) {
  pmap(
    fields[c("argument", "type", "required", "description", "default_value")],
    \(argument, type, required, description, default_value) {
      id <- paste0(prefix, argument)
      label <- cohort_field_label(argument)
      if (required) label <- paste(label, "*")
      value <- if (argument %in% names(values)) values[[argument]] else default_value
      choices <- cohort_field_choices(type, cohort_choices, codelist_choices)

      if (type %in% c("cohort_name", "codelist_name", "sex", "sex1", "cohort_exit", "cohort_overlap")) {
        if (type %in% c("cohort_name", "codelist_name") &&
            length(value) && !value %in% choices) {
          choices <- c(choices, set_names(value, paste("Unavailable", value)))
        }
        if (type != "sex") choices <- c("Choose an option" = "", choices)
        control <- selectizeInput(
          id, label, choices = choices, selected = value, multiple = type == "sex", width = "100%"
        )
      } else if (type == "logical1") {
        control <- checkboxInput(id, label, value = isTRUE(value))
      } else if (type == "intervals") {
        control <- textAreaInput(
          id, label, value = paste(map_chr(value, format_cohort_field), collapse = "\n"),
          rows = 3, width = "100%", placeholder = "One age band per line, such as 18, 65"
        )
      } else {
        placeholder <- switch (type,
          interval = "0, Inf",
          date_range = "YYYY-MM-DD, YYYY-MM-DD",
          NULL
        )
        control <- textInput(
          id, label, value = format_cohort_field(value), width = "100%", placeholder = placeholder
        )
      }

      tags$div(control, if (!is.na(description)) tags$div(class = "form-text", description))
    }
  )
}

parse_cohort_pair <- function(value, type, label) {
  parts <- trimws(strsplit(paste0(value, " "), ",", fixed = TRUE)[[1L]])
  if (length(parts) != 2L) cli_abort("{label} needs two comma-separated values.")

  if (type == "date_range") {
    parts[parts %in% c("", "NA")] <- NA_character_
    dates <- as.Date(parts, format = "%Y-%m-%d")
    if (any(!is.na(parts) & (is.na(dates) | format(dates, "%Y-%m-%d") != parts))) {
      cli_abort("{label} needs dates in YYYY-MM-DD format or NA for an open bound.")
    }
    return(dates)
  }

  numbers <- suppressWarnings(as.numeric(parts))
  if (anyNA(numbers)) cli_abort("{label} needs two numbers.")
  numbers
}

cohort_field_values <- function(fields, input, prefix) {
  pmap(fields[c("argument", "type", "required")], \(argument, type, required) {
    value <- input[[paste0(prefix, argument)]]
    if (type == "logical1") return(value)
    value <- value %||% character()
    if (!type %in% c("cohort_name", "codelist_name")) value <- trimws(value)
    label <- cohort_field_label(argument)
    if (!length(value) || all(!nzchar(value))) {
      if (required) cli_abort("Enter a value for {label}.")
      return(switch (type, intervals = list(), sex = character(), NULL))
    }
    switch (type,
      date_range = parse_cohort_pair(value, type, label),
      interval = parse_cohort_pair(value, type, label),
      intervals = {
        lines <- trimws(strsplit(value, "\n", fixed = TRUE)[[1L]])
        map(lines[nzchar(lines)], \(line) parse_cohort_pair(line, "interval", label))
      },
      positive_integer = {
        number <- suppressWarnings(as.numeric(value))
        if (is.na(number)) cli_abort("{label} needs a number.")
        number
      },
      value
    )
  }) |>
    set_names(fields$argument) |>
    discard(is.null)
}

cohort_inclusion_summary <- function(item) {
  choices <- cohort_type_choices("cohort_inclusion")
  fields <- cohort_fields("cohort_inclusion", item$inclusion_type)
  values <- map2_chr(fields$argument, fields$type, \(argument, field_type) {
    value <- item[[argument]]
    formatted <- switch (field_type,
      logical1 = if (value) "Yes" else "No",
      format_cohort_field(value)
    )
    paste(cohort_field_label(argument), formatted)
  })
  paste(c(names(choices)[match(item$inclusion_type, choices)], values), collapse = " · ")
}

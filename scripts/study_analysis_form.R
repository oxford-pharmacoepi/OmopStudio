study_analysis_components <- c(data_source_modifications = "data_source_modification", analyses = "analysis")
study_analysis_type_fields <- paste0(study_analysis_components, "_type") |>
    set_names(names(study_analysis_components))

study_analysis_schema <- function(collection, version, type = NULL) {
    component <- study_analysis_components[[collection]]
    if ("sapSchemaInfo" %in% getNamespaceExports("OmopSap")) {
        schema <- OmopSap::sapSchemaInfo(component, type, sapSchemaVersion = version)
        if (is.null(type)) return(set_names(schema$type_id, schema$label))
    } else {
        schema <- suppressMessages(OmopSap::sapTypeInfo(component, type, sapSchemaVersion = version))
        if (is.null(type)) return(set_names(schema$type, schema$label))
        schema <- schema |>
            mutate(
                argument = tolower(gsub("([a-z0-9])([A-Z])", "\\1_\\2", .data$argument)),
                required = is.na(.data$default),
                # Defaults come from the installed OmopSap package schema.
                default_value = map(.data$default, \(value) {
                    if (!is.na(value)) eval(str2lang(value), envir = baseenv())
                })
            )
    }
    schema |>
        filter(!.data$argument %in% c("data_source_name", study_analysis_type_fields[[collection]]))
}

study_analysis_choices <- function(type, sap) {
    switch(type,
        cohort_names = names(sap$cohorts) %||% character(),
        omop_tables = c("observation_period", "visit_occurrence", "visit_detail", "specimen",
                        "note", "condition_occurrence", "drug_exposure", "procedure_occurrence",
                        "device_exposure", "measurement", "observation", "death"),
        time_interval = c("weeks", "months", "quarters", "years", "overall"),
        prevalence_interval = c("weeks", "months", "quarters", "years"),
        time_point = c("start", "middle", "end"),
        level = c("person", "record")
    )
}

study_reference_options <- function(options, selected) {
    missing <- setdiff(selected, unname(options))
    if (length(missing)) {
        options <- c(set_names(options, names(options) %||% options), set_names(missing, paste("Unavailable", missing)))
    }
    positions <- match(unique(c(selected, unname(options))), unname(options))
    options[positions]
}

study_analysis_editor <- function(collection, sap, item, name) {
    analysis <- collection == "analyses"
    sources <- study_component_choices("data_sources", sap$data_sources)
    selected <- item$data_source_name
    tagList(
        if (analysis) textInput("study_component_name", "Analysis name", name, width = "100%"),
        selectInput("study_analysis_type", if (analysis) "Analysis type" else "Modification type",
                    choices = study_analysis_schema(collection, sap$sap_schema_version),
                    selected = item[[study_analysis_type_fields[[collection]]]], selectize = FALSE, width = "100%"),
        selectizeInput("study_analysis_sources", "Data sources", choices = study_reference_options(sources, selected),
                       selected = selected, multiple = TRUE, width = "100%"),
        tags$p(class = "form-text", "Leave empty to use all data sources in this study."),
        uiOutput("study_analysis_fields", class = "studio-source-form-fields")
    )
}

study_analysis_controls <- function(schema, values, sap, prefix) {
    pmap(schema[c("argument", "type", "required", "description", "default_value")],
        \(argument, type, required, description, default_value) {
            id <- paste0(prefix, argument)
            label <- cohort_field_label(argument)
            if (required) label <- paste(label, "*")
            value <- if (argument %in% names(values)) values[[argument]] else default_value
            choices <- study_analysis_choices(type, sap)
            if (!is.null(choices)) {
                if (type == "cohort_names") choices <- study_reference_options(choices, value)
                multiple <- type %in% c("cohort_names", "omop_tables")
                if (!multiple) choices <- c("Choose an option" = "", choices)
                control <- selectizeInput(id, label, choices, selected = value, multiple = multiple, width = "100%")
            } else if (type == "logical1") {
                control <- checkboxInput(id, label, value = isTRUE(value), width = "100%")
            } else if (type == "strata") {
                lines <- map_chr(value, \(columns) paste(columns, collapse = ", "))
                control <- textAreaInput(id, label, paste(lines, collapse = "\n"), rows = 3, width = "100%",
                                         placeholder = "One group per line, columns separated by commas")
            } else if (type == "omop_type_concept_ids") {
                control <- textAreaInput(id, label, paste(value, collapse = "\n"), rows = 3, width = "100%",
                                         placeholder = "One ID per line, or separate IDs with commas")
            } else {
                placeholder <- switch(type, date_range = "YYYY-MM-DD, NA", date = "YYYY-MM-DD", NULL)
                control <- textInput(id, label, format_cohort_field(value), width = "100%", placeholder = placeholder)
            }
            tags$div(control, if (!is.na(description) && nzchar(description)) tags$div(class = "form-text", description))
        }
    )
}

study_analysis_lines <- function(value) {
    lines <- trimws(strsplit(value, "\n", fixed = TRUE)[[1L]])
    lines[nzchar(lines)]
}

study_analysis_values <- function(schema, input, sap, prefix) {
    pmap(schema[c("argument", "type", "required", "default_value")],
        \(argument, type, required, default_value) {
            value <- input[[paste0(prefix, argument)]]
            label <- cohort_field_label(argument)
            if (type == "logical1") {
                req(is.logical(value), length(value) == 1L, !is.na(value))
                return(value)
            }
            if (!length(value) || identical(value, "")) {
                if (required) cli_abort("Enter a value for {label}.")
                return(default_value)
            }
            switch(type,
                cohort_names = {
                    if (!all(value %in% names(sap$cohorts))) cli_abort("Choose {label} from this study.")
                    value
                },
                date_range = parse_cohort_pair(value, type, label),
                integer = {
                    number <- suppressWarnings(as.numeric(value))
                    if (length(number) != 1L || is.na(number)) cli_abort("{label} needs a whole number.")
                    number
                },
                strata = map(study_analysis_lines(value), \(line) {
                    trimws(strsplit(paste0(line, " "), ",", fixed = TRUE)[[1L]])
                }),
                omop_type_concept_ids = {
                    ids <- trimws(strsplit(value, "[,[:space:]]+")[[1L]])
                    study_concept_ids(ids[nzchar(ids)])
                },
                value
            )
        }
    ) |>
        set_names(schema$argument)
}

set_study_analysis <- function(sap, collection, key, name, type, input) {
    version <- sap$sap_schema_version
    req(is_string(type), type %in% study_analysis_schema(collection, version))
    sources <- input$study_analysis_sources %||% character()
    if (!all(sources %in% names(sap$data_sources))) cli_abort("Choose data sources from this study.")
    schema <- study_analysis_schema(collection, version, type)
    values <- study_analysis_values(schema, input, sap, paste0("study_analysis_", type, "_"))
    item <- c(set_names(list(type), study_analysis_type_fields[[collection]]), list(data_source_name = sources), values)
    if (collection == "analyses") return(set_study_component(sap, collection, key, name, item))

    modifications <- unclass(sap$data_source_modifications)
    modifications[[key %||% (length(modifications) + 1L)]] <- item
    sap$data_source_modifications <- modifications
    sap
}

move_study_modification <- function(sap, index, offset) {
    modifications <- unclass(sap$data_source_modifications)
    next_index <- index + offset
    if (all(c(index, next_index) %in% seq_along(modifications))) {
        modifications[c(index, next_index)] <- modifications[c(next_index, index)]
        sap$data_source_modifications <- modifications
    }
    sap
}

study_analysis_summary <- function(collection, item) {
    sources <- if (length(item$data_source_name)) paste(item$data_source_name, collapse = ", ") else "All study data sources"
    if (collection == "analyses") return(paste(cohort_field_label(item$analysis_type), sources, sep = " · "))

    details <- switch(item$data_source_modification_type,
        trim_observation_period = format_cohort_field(item$date_range),
        filter_type = {
            ids <- item$type_concept_id
            preview <- paste(head(ids, 3L), collapse = ", ")
            if (length(ids) > 3L) preview <- paste0(preview, " (", length(ids), " total)")
            c(paste(item$table, collapse = ", "), paste("Type concept IDs", preview))
        }
    )
    paste(c(sources, details), collapse = " · ")
}

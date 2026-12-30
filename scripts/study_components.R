# Study component library, schema, forms, and controls.

study_component_labels <- c(
    data_sources = "data source", codelists = "codelist", cohorts = "cohort",
    data_source_modifications = "data source modification", analyses = "analysis"
)
study_library_types <- c(data_sources = "data_source", codelists = "codelist", cohorts = "cohort")

study_component_name <- function(collection, name, item) {
    if (collection == "data_source_modifications") {
        return(paste0(name, ". ", cohort_field_label(item$data_source_modification_type)))
    }
    if (collection != "data_sources") return(name)
    paste0(item$administrative_details$data_source_name, " (", name, ")")
}

study_component_choices <- function(collection, items) {
    if (!length(items)) return(character())
    labels <- imap_chr(items, \(item, name) study_component_name(collection, name, item))
    set_names(names(items), unname(labels))
}

study_library_rows <- function(collection, user) {
    type <- study_library_types[[collection]]
    element_access_rows(user, type) |>
        arrange(.data$name, .data$element_id)
}

read_study_library_items <- function(collection, ids, user) {
    if (!is.character(ids) || !length(ids) || anyDuplicated(ids) ||
        !all(ids %in% study_library_rows(collection, user)$element_id)) {
        cli_abort("Check that all selected items are still available in your library.")
    }
    type <- study_library_types[[collection]]
    list_flatten(map(ids, \(id) {
        tryCatch(with_element_file(type, id, user, \(path, row) read_study_components(collection, path)),
                 error = function(error) {
            cli_abort("Could not read a selected item. Check that it is still available in your library.")
        })
    }))
}

read_study_components <- function(collection, path, filename = basename(path)) {
    parsed <- read_json(path, simplifyVector = TRUE)
    if (is.list(parsed) && is_string(parsed$sap_schema_version) && !is.null(parsed$study)) {
        components <- OmopSap::importSap(path, validation = "none")[[collection]]
    } else {
        components <- switch(collection,
            data_sources = read_data_sources(path),
            cohorts = read_cohort(path, multiple = TRUE),
            codelists = read_study_codelists(parsed, path, filename)
        )
    }
    if (!length(components)) cli_abort("This file does not contain any {study_component_labels[[collection]]}s.")
    components
}

read_study_codelists <- function(parsed, path, filename) {
    if (is.list(parsed) && length(parsed) && !is.null(names(parsed))) {
        if (every(parsed, \(item) is.data.frame(item) && "concept_id" %in% names(item))) {
            return(map(omopgenerics::newCodelistWithDetails(parsed), \(item) {
                list(type = "codelist_with_details", content = item)
            }))
        }
        if (every(parsed, is.numeric)) {
            return(map(omopgenerics::newCodelist(parsed), \(ids) {
                list(type = "codelist", content = tibble(concept_id = ids))
            }))
        }
    }

    # The OmopGenerics JSON import uses the original filename for unnamed sets.
    directory <- tempfile("study-codelist-")
    if (!dir.create(directory, mode = "0700")) cli_abort("Could not prepare the codelist upload.")
    on.exit(unlink(directory, recursive = TRUE))
    file <- file.path(directory, paste0(tools::file_path_sans_ext(basename(filename)), ".json"))
    if (!file.copy(path, file)) cli_abort("Could not read the codelist upload.")
    rules <- omopgenerics::importConceptSetExpression(file, type = "json")
    flags <- c("descendants", "mapped", "excluded")
    if (any(map_lgl(rules, \(item) any(as.matrix(item[flags]))))) {
        return(map(rules, \(item) list(type = "concept_set_expression", content = item)))
    }
    details <- omopgenerics::importCodelistWithDetails(file, type = "json")
    map(details, \(item) list(type = "codelist_with_details", content = item))
}

format_study_codes <- function(item) {
    content <- item$content
    if (identical(item$type, "concept_set_expression")) {
        return(paste(content$concept_id, content$descendants, content$mapped, content$excluded,
                     sep = ", ", collapse = "\n"))
    }
    paste(content$concept_id, collapse = "\n")
}

study_codelist_values <- function(text, original) {
    type <- original$type %||% "codelist"
    if (!is.null(original) && identical(text, format_study_codes(original))) return(original)
    if (!is_string(text)) cli_abort("Enter the concept IDs.")
    if (!nzchar(trimws(text))) cli_abort("Enter the concept IDs.")
    if (type == "concept_set_expression") {
        lines <- trimws(strsplit(text, "\n", fixed = TRUE)[[1L]])
        rows <- map(lines[nzchar(lines)], \(line) {
            fields <- trimws(strsplit(paste0(line, " "), ",", fixed = TRUE)[[1L]])
            if (length(fields) == 1L) fields <- c(fields, rep("FALSE", 3L))
            if (length(fields) != 4L || !all(toupper(fields[-1L]) %in% c("TRUE", "FALSE"))) {
                cli_abort("Enter an ID followed by three TRUE or FALSE flags, or an ID alone, on each line.")
            }
            tibble(concept_id = fields[[1L]], descendants = toupper(fields[[2L]]) == "TRUE",
                   mapped = toupper(fields[[3L]]) == "TRUE", excluded = toupper(fields[[4L]]) == "TRUE")
        }) |>
            list_rbind()
        rows$concept_id <- codelist_concept_ids(rows$concept_id)
        entry <- omopgenerics::newConceptSetExpression(list(codes = rows))[[1L]]
        return(list(type = type, content = entry))
    }

    ids <- parse_codelist_ids(text)
    content <- tibble(concept_id = ids)
    if (type == "codelist_with_details") {
        content <- original$content[match(ids, original$content$concept_id), , drop = FALSE]
        content$concept_id <- ids
    }
    list(type = type, content = content)
}

rename_study_references <- function(sap, collection, old, new) {
    rename <- function(item, fields) {
        for (field in intersect(fields, names(item))) {
            value <- item[[field]]
            matches <- value %in% old
            if (any(matches)) {
                value[matches] <- new
                item[[field]] <- value
            }
        }
        item
    }

    if (collection == "data_sources") {
        sap$data_source_modifications <- map(sap$data_source_modifications, rename, "data_source_name")
        sap$analyses <- map(sap$analyses, rename, "data_source_name")
    } else {
        field <- if (collection == "cohorts") "target_cohort" else "concept_set"
        sap$cohorts <- map(sap$cohorts, \(item) {
            item$base_cohort <- rename(item$base_cohort, field)
            item
        })
        if (collection == "cohorts") {
            version <- sap$sap_schema_version
            sap$analyses <- map(sap$analyses, \(item) {
                schema <- study_analysis_schema("analyses", version, item$analysis_type)
                rename(item, schema$argument[schema$type %in% c("cohort_name", "cohort_names")])
            })
        }
    }
    sap
}

set_study_component <- function(sap, collection, old, name, item) {
    if (!is_string(name) || !nzchar(name)) cli_abort("Enter the {study_component_labels[[collection]]} name.")
    items <- sap[[collection]]
    if (name %in% names(items) && !identical(old, name)) {
        identifier <- if (collection == "data_sources") "acronym" else "name"
        cli_abort("Choose a unique {study_component_labels[[collection]]} {identifier} for this study.")
    }
    if (!is.null(old)) items[[old]] <- NULL
    if (collection == "codelists") {
        contents <- set_names(list(item$content), name)
        item <- switch(item$type,
            codelist = omopgenerics::newCodelist(map(contents, "concept_id")),
            codelist_with_details = omopgenerics::newCodelistWithDetails(contents),
            concept_set_expression = omopgenerics::newConceptSetExpression(contents)
        )
    }
    items[[name]] <- item
    sap[[collection]] <- items
    if (!is.null(old) && !identical(old, name) && collection %in% names(study_library_types)) {
        sap <- rename_study_references(sap, collection, old, name)
    }
    sap
}

check_study_batch_names <- function(sap, collection, items) {
    keys <- names(items)
    if (length(keys) != length(items) || anyNA(keys) || any(!nzchar(trimws(keys)))) {
        cli_abort("Each item needs a name. Add unnamed items individually to name them.")
    }
    conflicts <- unique(c(keys[duplicated(keys)], intersect(keys, names(sap[[collection]]))))
    if (length(conflicts)) {
        cli_abort(c("These names or acronyms are already in use: {conflicts}.",
                    "i" = "Change the selection or add the conflicting items individually to rename them."))
    }
}

remove_study_component <- function(sap, collection, name) {
    if (collection %in% names(study_analysis_components)) {
        sap[[collection]][[name]] <- NULL
        return(sap)
    }
    previous <- OmopSap::checkSap(sap, validation = "silent")
    sap[[collection]][[name]] <- NULL
    missing <- OmopSap::checkSap(sap, validation = "silent") |>
        anti_join(previous, by = c("path", "message"))
    if (nrow(missing)) {
        cli_abort(c("Update these references before removing this item.", set_names(missing$message, rep("i", nrow(missing)))))
    }
    sap
}

check_study_cohort_targets <- function(sap, name, old, base) {
    target <- base$target_cohort
    visited <- c(name, old)
    while (length(target)) {
        if (target %in% visited) cli_abort("Choose a target cohort that does not refer back to this cohort.")
        visited <- c(visited, target)
        target <- sap$cohorts[[target]]$base_cohort$target_cohort
    }
}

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

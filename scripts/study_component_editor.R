study_component_button <- function(label, action, collection = NULL, key = NULL,
                                   event = "study_component_action", description = label) {
    tags$button(
        type = "button", class = "btn btn-sm btn-outline-secondary",
        `aria-label` = description, `data-action` = action, `data-collection` = collection,
        `data-key` = key,
        onclick = paste0("Shiny.setInputValue('", event, "', this.dataset, {priority: 'event'});"),
        label
    )
}

study_component_server <- function(input, output, session, user, sap) {
    editor <- reactiveVal(NULL)
    criteria <- reactiveVal(list())
    criterion <- reactiveVal(NULL)
    cohort_types <- cohort_type_choices("cohort")
    criterion_types <- cohort_type_choices("cohort_inclusion")

    close_editor <- function() {
        if (!is.null(isolate(editor()))) removeModal()
        editor(NULL)
        criteria(list())
        criterion(NULL)
    }
    report <- function(error) {
        showNotification(conditionMessage(error), type = "error")
        NULL
    }
    editor_footer <- function(id, label) {
        tagList(
            actionButton("study_component_cancel", "Cancel", class = "btn-secondary"),
            if (!is.null(id)) actionButton(id, label, class = "btn-primary")
        )
    }

    output$study_contents <- renderUI({
        value <- sap()
        if (is.null(value)) return(NULL)
        headings <- c(data_sources = "Data sources", codelists = "Codelists", cohorts = "Cohorts",
                      data_source_modifications = "Data source modifications", analyses = "Analyses")
        imap(headings, \(heading, collection) {
            items <- value[[collection]]
            ordered <- collection == "data_source_modifications"
            keys <- if (ordered) seq_along(items) else names(items)
            tags$section(
                class = "studio-source-form-section",
                tags$h2(heading),
                if (ordered && length(items)) tags$p(class = "form-text", "Modifications apply in the order shown."),
                tags$div(class = "d-flex flex-wrap gap-2 mb-3",
                    if (collection %in% names(study_library_types)) tagList(
                        study_component_button("Copy from library", "library", collection),
                        study_component_button("Import JSON", "import", collection)
                    ),
                    study_component_button("Create", "create", collection)
                ),
                if (length(items)) tags$ul(class = "studio-source-list", map(keys, \(key) {
                    label <- study_component_name(collection, key, items[[key]])
                    tags$li(class = "studio-source-row",
                        tags$div(
                            tags$span(class = "studio-source-name", label),
                            if (collection %in% names(study_analysis_components)) {
                                tags$small(class = "text-muted", study_analysis_summary(collection, items[[key]]))
                            }
                        ),
                        tags$div(class = "d-flex flex-wrap gap-2",
                            if (ordered && key > 1L) study_component_button(
                                "Move up", "up", collection, key, description = paste("Move modification", key, "up")
                            ),
                            if (ordered && key < length(items)) study_component_button(
                                "Move down", "down", collection, key, description = paste("Move modification", key, "down")
                            ),
                            study_component_button("Edit", "edit", collection, key, description = paste("Edit", label)),
                            study_component_button("Remove", "remove", collection, key, description = paste("Remove", label))
                        )
                    )
                })) else tags$p(class = "studio-empty-state", paste("No", tolower(heading), "in this study."))
            )
        })
    })

    open_editor <- function(collection, item = NULL, name = "", old = NULL) {
        editor(list(mode = "edit", collection = collection, item = item, old = old))
        label <- study_component_labels[[collection]]
        criteria(unclass(item$inclusions %||% list()))
        criterion(NULL)
        body <- switch(collection,
            data_sources = data_source_form(item %||% list(), "study_source_"),
            codelists = tagList(
                textInput("study_component_name", "Codelist name", name, width = "100%"),
                textAreaInput("study_codes", "Concept IDs", format_study_codes(item), width = "100%", rows = 7),
                tags$p(class = "form-text", if (identical(item$type, "concept_set_expression")) {
                    "One ID per line, optionally followed by TRUE or FALSE for descendants, mapped, and excluded, in that order."
                } else {
                    "Separate OMOP concept IDs with commas or line breaks."
                })
            ),
            cohorts = tagList(
                textInput("study_component_name", "Cohort name", name, width = "100%"),
                selectInput("study_cohort_type", "Base cohort type", choices = cohort_types,
                            selected = item$base_cohort$cohort_type %||% "denominator", selectize = FALSE, width = "100%"),
                uiOutput("study_cohort_fields", class = "studio-source-form-fields"),
                tags$div(class = "d-flex align-items-center justify-content-between gap-2 mt-4 mb-2",
                    tags$h3(class = "h5 mb-0", "Inclusion criteria"),
                    actionButton("study_add_criterion", "Add criterion", class = "btn-outline-secondary btn-sm")
                ),
                uiOutput("study_criteria"),
                uiOutput("study_criterion_editor")
            ),
            study_analysis_editor(collection, sap(), item, name)
        )
        showModal(modalDialog(
            title = paste(if (is.null(old)) "Add" else "Edit", label),
            body, size = "l", fade = FALSE,
            footer = editor_footer("study_component_apply", "Apply to draft")
        ))
    }

    choose_items <- function(collection, options, mode, items = NULL) {
        editor(list(mode = mode, collection = collection, items = items))
        showModal(modalDialog(
            title = if (mode == "library") "Copy from library" else "Choose items to import",
            if (length(options)) {
                selectizeInput("study_component_choice", "Items to add", options,
                               multiple = TRUE, width = "100%", options = list(plugins = "remove_button"))
            } else {
                tags$p("Your library has no readable items of this type.")
            },
            fade = FALSE,
            footer = editor_footer(if (length(options)) "study_component_pick" else NULL, "Continue")
        ))
    }

    observeEvent(input$study_component_action, {
        req(input$studio_nav == "studyForm", sap(), is.null(editor()))
        action <- input$study_component_action
        req(is.list(action), is_string(action$collection), action$collection %in% names(study_component_labels),
            is_string(action$action))
        collection <- action$collection
        key <- action$key
        if (action$action == "create") {
            open_editor(collection)
        } else if (action$action == "library") {
            req(collection %in% names(study_library_types))
            rows <- tryCatch(study_library_rows(collection, user), error = report)
            if (is.null(rows)) return()
            duplicates <- duplicated(rows$name) | duplicated(rows$name, fromLast = TRUE)
            labels <- rows$name
            labels[duplicates] <- paste(labels[duplicates], rows$element_id[duplicates], sep = " · ")
            choose_items(collection, set_names(rows$element_id, labels), "library")
        } else if (action$action == "import") {
            req(collection %in% names(study_library_types))
            editor(list(mode = "import", collection = collection))
            showModal(modalDialog(
                title = "Import JSON",
                fileInput("study_component_file", "JSON files", multiple = TRUE,
                          accept = c(".json", "application/json")),
                fade = FALSE, footer = editor_footer(NULL, NULL)
            ))
        } else {
            req(is_string(key))
            items <- sap()[[collection]]
            ordered <- collection == "data_source_modifications"
            if (ordered) {
                req(grepl("^[0-9]+$", key))
                key <- suppressWarnings(as.integer(key))
            }
            req(key %in% if (ordered) seq_along(items) else names(items))
            item <- items[[key]]
            if (action$action == "edit") {
                open_editor(collection, item, key, old = key)
            } else if (ordered && action$action %in% c("up", "down")) {
                offset <- if (action$action == "up") -1L else 1L
                sap(move_study_modification(sap(), key, offset))
            } else if (action$action == "remove") {
                editor(list(mode = "remove", collection = collection, old = key))
                showModal(modalDialog(
                    title = paste("Remove", study_component_labels[[collection]]),
                    tags$p("Remove", tags$strong(study_component_name(collection, key, item)), "from this draft?"),
                    fade = FALSE, footer = editor_footer("study_component_remove", "Remove from draft")
                ))
            }
        }
    })

    cohort_reference_fields <- function(item) {
        cohort_fields("cohort", item$base_cohort$cohort_type) |>
            filter(.data$type %in% c("cohort_name", "codelist_name"))
    }
    review_items <- function(collection, items) {
        if (length(items) == 1L) {
            open_editor(collection, items[[1L]], names(items)[[1L]])
            return()
        }
        value <- req(sap())
        check_study_batch_names(value, collection, items)
        editor(list(mode = "batch", collection = collection, items = items))
        showModal(modalDialog(
            title = paste("Add", length(items), "items to draft"),
            tags$ul(class = "list-group list-group-flush", map(seq_along(items), \(index) {
                name <- names(items)[[index]]
                item <- items[[index]]
                tags$li(class = "list-group-item px-0",
                    tags$strong(study_component_name(collection, name, item)),
                    if (collection == "cohorts") {
                        fields <- cohort_reference_fields(item)
                        original <- item$base_cohort$target_cohort %||% item$base_cohort$concept_set
                        tagList(
                            if (length(original)) tags$p(class = "form-text", "Original reference", tags$strong(original)),
                            cohort_field_controls(fields, prefix = paste0("study_batch_", index, "_"),
                                                  cohort_choices = setdiff(c(names(value$cohorts), names(items)), name),
                                                  codelist_choices = names(value$codelists))
                        )
                    }
                )
            })),
            fade = FALSE, footer = editor_footer("study_component_batch_apply", "Add to draft")
        ))
    }
    observeEvent(input$study_component_pick, {
        state <- req(editor(), input$studio_nav == "studyForm")
        ids <- input$study_component_choice
        req(is.character(ids), length(ids), !anyNA(ids), all(nzchar(ids)), !anyDuplicated(ids))
        tryCatch({
            if (state$mode == "library") {
                items <- read_study_library_items(state$collection, ids, user)
            } else {
                keys <- as.character(seq_along(state$items))
                req(state$mode == "file_contents", all(ids %in% keys))
                items <- state$items[match(ids, keys)]
            }
            review_items(state$collection, items)
        }, shiny.silent.error = function(error) NULL, error = report)
    })
    observeEvent(input$study_component_file, {
        state <- req(editor(), input$studio_nav == "studyForm")
        req(state$mode == "import")
        file <- input$study_component_file
        upload <- session$`@fileUploadContext`()
        req(is.data.frame(file), nrow(file) > 0L, is.character(file$datapath), is.character(file$name),
            all(map_lgl(file$datapath, \(path) isTRUE(upload$owns(path)))))
        tryCatch({
            contents <- map2(file$datapath, file$name, \(path, filename) {
                tryCatch(read_study_components(state$collection, path, filename), error = function(error) {
                    cli_abort("{basename(filename)} is not a valid JSON file for {study_component_labels[[state$collection]]}s.")
                })
            })
            items <- list_flatten(contents)
            if (length(items) == 1L) {
                review_items(state$collection, items)
            } else {
                labels <- names(study_component_choices(state$collection, items))
                if (nrow(file) > 1L) labels <- paste(labels, rep(basename(file$name), lengths(contents)), sep = " · ")
                options <- set_names(as.character(seq_along(items)), make.unique(labels, sep = " · "))
                choose_items(state$collection, options, "file_contents", items)
            }
        }, error = report)
    })
    observeEvent(input$study_component_batch_apply, {
        state <- req(editor(), input$studio_nav == "studyForm")
        req(state$mode == "batch")
        value <- tryCatch({
            value <- req(sap())
            collection <- state$collection
            items <- state$items
            check_study_batch_names(value, collection, items)
            if (collection == "data_sources") {
                items <- OmopSap::newSapDataSource(items, sapSchemaVersion = value$sap_schema_version)
            } else if (collection == "cohorts") {
                for (index in seq_along(items)) {
                    item <- items[[index]]
                    name <- names(items)[[index]]
                    fields <- cohort_reference_fields(item)
                    references <- cohort_field_values(fields, input, paste0("study_batch_", index, "_"))
                    if (!all(references$target_cohort %in% setdiff(c(names(value$cohorts), names(items)), name)) ||
                        !all(references$concept_set %in% names(value$codelists))) {
                        cli_abort("Choose a reference within the study for {name}.")
                    }
                    item$base_cohort[names(references)] <- references
                    items[[index]] <- item
                }
                items <- OmopSap::newSapCohort(items, sapSchemaVersion = value$sap_schema_version)
            }
            for (name in names(items)) {
                value <- set_study_component(value, collection, NULL, name, items[[name]])
            }
            if (collection == "cohorts") {
                for (name in names(items)) check_study_cohort_targets(value, name, NULL, items[[name]]$base_cohort)
            }
            value
        }, shiny.silent.error = function(error) NULL, error = report)
        if (is.null(value)) return()
        sap(value)
        close_editor()
    })
    observeEvent(input$study_component_cancel, close_editor())
    observeEvent(input$study_component_remove, {
        state <- req(editor(), input$studio_nav == "studyForm")
        req(state$mode == "remove")
        value <- tryCatch(remove_study_component(req(sap()), state$collection, state$old), error = report)
        if (is.null(value)) return()
        sap(value)
        close_editor()
    })

    output$study_analysis_fields <- renderUI({
        state <- req(editor())
        type <- req(input$study_analysis_type)
        collection <- state$collection
        req(collection %in% names(study_analysis_components))
        value <- req(sap())
        version <- value$sap_schema_version
        req(type %in% study_analysis_schema(collection, version))
        fields <- study_analysis_schema(collection, version, type)
        original <- if (identical(type, state$item[[study_analysis_type_fields[[collection]]]])) state$item else list()
        study_analysis_controls(fields, original, value, paste0("study_analysis_", type, "_"))
    })

    cohort_targets <- function(state) setdiff(names(sap()$cohorts), state$old)
    output$study_cohort_fields <- renderUI({
        state <- req(editor())
        type <- req(input$study_cohort_type)
        req(state$collection == "cohorts", type %in% cohort_types)
        base <- state$item$base_cohort
        values <- if (identical(base$cohort_type, type)) base else list()
        original_reference <- NULL
        if (is.null(state$old)) {
            original_reference <- values$target_cohort %||% values$concept_set
            values$target_cohort <- values$concept_set <- NULL
        }
        tagList(
            if (length(original_reference)) tags$p(
                class = "form-text", "Original reference", tags$strong(original_reference),
                "· Select the matching item in this study."
            ),
            cohort_field_controls(cohort_fields("cohort", type), values, paste0("study_cohort_", type, "_"),
                                  cohort_targets(state), names(sap()$codelists))
        )
    })

    output$study_criteria <- renderUI({
        items <- criteria()
        if (!length(items)) return(tags$p(class = "small", "No inclusion criteria yet."))
        tags$ol(class = "studio-source-list", imap(items, \(item, index) {
            button <- function(label, action) study_component_button(label, action, key = index, event = "study_criterion_action")
            tags$li(class = "studio-source-row",
                tags$span(paste0(index, ". ", cohort_inclusion_summary(item))),
                tags$div(class = "d-flex flex-wrap gap-2",
                    button("Edit", "edit"),
                    if (index > 1L) button("Move up", "up"),
                    if (index < length(items)) button("Move down", "down"),
                    button("Remove", "remove")
                )
            )
        }))
    })
    observeEvent(input$study_add_criterion, {
        req(editor()$mode == "edit", editor()$collection == "cohorts", is.null(criterion()))
        criterion(list(index = length(criteria()) + 1L, item = NULL))
    })
    observeEvent(input$study_criterion_action, {
        req(editor()$mode == "edit", editor()$collection == "cohorts", is.null(criterion()))
        action <- input$study_criterion_action
        items <- criteria()
        req(is.list(action), is_string(action$action), is_string(action$key), grepl("^[0-9]+$", action$key))
        index <- suppressWarnings(as.integer(action$key))
        req(index %in% seq_along(items))
        if (action$action == "edit") {
            criterion(list(index = index, item = items[[index]]))
        } else if (action$action == "remove") {
            criteria(items[-index])
        } else if (action$action %in% c("up", "down")) {
            next_index <- index + if (action$action == "up") -1L else 1L
            req(next_index %in% seq_along(items))
            items[c(index, next_index)] <- items[c(next_index, index)]
            criteria(items)
        }
    })
    output$study_criterion_editor <- renderUI({
        state <- criterion()
        if (is.null(state)) return(NULL)
        tags$section(class = "border rounded p-3 mt-3",
            selectInput("study_criterion_type", "Criterion type", criterion_types,
                        selected = state$item$inclusion_type, selectize = FALSE, width = "100%"),
            uiOutput("study_criterion_fields", class = "studio-source-form-fields"),
            tags$div(class = "d-flex gap-2 mt-3",
                actionButton("study_criterion_cancel", "Cancel criterion", class = "btn-outline-secondary btn-sm"),
                actionButton("study_criterion_apply", "Apply criterion", class = "btn-primary btn-sm")
            )
        )
    })
    output$study_criterion_fields <- renderUI({
        state <- req(criterion())
        type <- req(input$study_criterion_type)
        req(type %in% criterion_types)
        values <- if (identical(state$item$inclusion_type, type)) state$item else list()
        cohort_field_controls(cohort_fields("cohort_inclusion", type), values, paste0("study_criterion_", type, "_"))
    })
    observeEvent(input$study_criterion_cancel, criterion(NULL))
    observeEvent(input$study_criterion_apply, {
        state <- req(criterion())
        type <- req(input$study_criterion_type)
        req(type %in% criterion_types)
        item <- tryCatch({
            fields <- cohort_fields("cohort_inclusion", type)
            values <- cohort_field_values(fields, input, paste0("study_criterion_", type, "_"))
            OmopSap::newSapCohortInclusion(c(list(inclusion_type = type), values), sapSchemaVersion = sap()$sap_schema_version)[[1L]]
        }, error = report)
        if (is.null(item)) return()
        items <- criteria()
        items[[state$index]] <- item
        criteria(items)
        criterion(NULL)
    })

    observeEvent(input$study_component_apply, {
        state <- req(editor(), input$studio_nav == "studyForm")
        req(state$mode == "edit")
        if (!is.null(criterion())) {
            showNotification("Apply or cancel the inclusion criterion first.", type = "warning")
            return()
        }
        value <- tryCatch({
            collection <- state$collection
            name <- trimws(input$study_component_name %||% "")
            if (collection == "data_sources") {
                arguments <- data_source_arguments(input, "study_source_")
                if (is.null(arguments$dataSourceName) || is.null(arguments$dataSourceAcronym)) {
                    cli_abort("Enter a data source name and acronym.")
                }
                source <- do.call(OmopSap::createSapDataSource, arguments)
                name <- names(source)[[1L]]
                item <- source[[1L]]
                if (!is.null(state$item)) {
                    # Keep the original text for fields the researcher has left as they were.
                    item <- imap(item, \(section, section_name) imap(section, \(value, field) {
                        original <- state$item[[section_name]][[field]]
                        if (is_string(original) && identical(value, trimws(original))) original else value
                    }))
                    name <- item$administrative_details$data_source_acronym
                }
            } else if (collection == "codelists") {
                item <- study_codelist_values(input$study_codes, state$item)
            } else if (collection == "cohorts") {
                type <- req(input$study_cohort_type)
                req(type %in% cohort_types)
                fields <- cohort_fields("cohort", type)
                base <- c(list(cohort_type = type), cohort_field_values(fields, input, paste0("study_cohort_", type, "_")))
                old_base <- if (!is.null(state$old)) state$item$base_cohort
                if (!is.null(base$target_cohort) && !base$target_cohort %in% c(cohort_targets(state), old_base$target_cohort)) {
                    cli_abort("Choose a target cohort in this study.")
                }
                if (!is.null(base$concept_set) && !base$concept_set %in% c(names(sap()$codelists), old_base$concept_set)) {
                    cli_abort("Choose a codelist in this study.")
                }
                check_study_cohort_targets(sap(), name, state$old, base)
                item <- list(base_cohort = base, inclusions = criteria())
            }
            if (collection %in% names(study_analysis_components)) {
                set_study_analysis(sap(), collection, state$old, name, input$study_analysis_type, input)
            } else {
                set_study_component(sap(), collection, state$old, name, item)
            }
        }, shiny.silent.error = function(error) NULL, error = report)
        if (is.null(value)) return()
        sap(value)
        close_editor()
    })

    close_editor
}

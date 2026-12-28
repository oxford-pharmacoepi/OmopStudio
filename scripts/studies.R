study_name <- function(sap) {
    title <- trimws(sap$study$title)
    if (nzchar(title)) return(title)
    id <- trimws(sap$study$study_id)
    if (nzchar(id)) id else "Untitled study"
}

study_path <- function(id, revision) {
    file.path(storage_dir, "study", paste0(id, "-", revision, ".json"))
}

study_access_rows <- function(user, id = NA_character_) {
    element_access_rows(user, "study", id) |>
        transmute(.data$element_id, .data$name, access = unname(element_roles[.data$access]))
}

with_study_file <- function(id, user, read, owner_only = FALSE) {
    allowed <- if (owner_only) "owner" else c("owner", "read", "write")
    with_element_file("study", id, user, \(path, row) read(path, row$study_revision[[1L]], row$role[[1L]]), allowed)
}

save_study <- function(sap, user, id = NULL, previous_revision = NULL) {
    directory <- file.path(storage_dir, "study")
    dir.create(directory, recursive = TRUE, mode = "0700", showWarnings = FALSE)
    if (!dir.exists(directory) || nzchar(Sys.readlink(directory)) || !Sys.chmod(directory, "0700")) {
        cli_abort("Could not prepare private study storage.")
    }
    staging <- tempfile(".rev-", tmpdir = directory)
    if (!dir.create(staging, mode = "0700", showWarnings = FALSE)) {
        cli_abort("Could not prepare the study file.")
    }
    on.exit(unlink(staging, recursive = TRUE), add = TRUE)
    revision <- substring(basename(staging), 2L)
    exported <- OmopSap::exportSap(sap, path = staging, validation = "none")
    if (!Sys.chmod(exported, "0600")) cli_abort("Could not protect the study file.")
    name <- study_name(sap)

    id <- dbWithTransaction(con, {
        dbExecute(con, "SET TRANSACTION ISOLATION LEVEL READ COMMITTED")
        if (is.null(id)) {
            id <- get_id("study")
            dbExecute(con, paste(
                "INSERT INTO", db_name("elements"),
                "(element_type, element_id, name, owner_id, created_at, updated_at, visibility, study_revision)",
                "VALUES ('study', $1, $2, $3, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, 'private', $4)"
            ), params = list(id, name, user, revision))
        } else {
            record <- require_element_access("study", id, user, c("owner", "write"), lock = "UPDATE")
            if (!identical(record$study_revision[[1L]], previous_revision)) {
                cli_abort("This study changed. Reopen it before saving.", class = "study_conflict")
            }
            dbExecute(con, paste(
                "UPDATE", db_name("elements"),
                "SET name = $1, study_revision = $2, updated_at = CURRENT_TIMESTAMP",
                "WHERE element_type = 'study' AND element_id = $3"
            ), params = list(name, revision, id))
        }

        # Publish a new file without overwriting the revision currently in use.
        if (!suppressWarnings(file.link(exported, study_path(id, revision)))) {
            cli_abort("Could not publish the study file.")
        }
        id
    })
    # Retire the old revision after the database commits. A failed commit may
    # have an unknown outcome, so leave both files available in that case.
    if (!is.null(previous_revision) && unlink(study_path(id, previous_revision)) != 0L) {
        cli_warn("The study was saved but its previous file could not be removed.")
    }
    invisible(id)
}

study_server <- function(input, output, session, user, elements_updated) {
    current <- reactiveVal(NULL)
    study_sap <- reactiveVal(NULL)
    reviewed <- reactiveVal(NULL)
    study_rows <- reactiveVal(NULL)
    importing <- reactiveVal(FALSE)
    reset_components <- study_component_server(input, output, session, user, study_sap)

    close_study <- function(navigate = TRUE) {
        reset_components()
        current(NULL)
        study_sap(NULL)
        reviewed(NULL)
        if (navigate) nav_select("studio_nav", selected = "studies")
    }

    open_study <- function(title, sap, id = NULL, revision = NULL, access = "owner", review = FALSE) {
        reset_components()
        current(list(title = title, sap = sap, id = id, revision = revision, access = access))
        study_sap(if (access != "read") sap else NULL)
        review <- review || access == "read"
        reviewed(if (review) sap else NULL)
        nav_select("studio_nav", selected = if (review) "studyReview" else "studyForm")
    }

    open_saved <- function(id, copy = FALSE, review = FALSE) {
        saved <- tryCatch(with_study_file(id, user, \(path, revision, access) {
            list(sap = OmopSap::importSap(path, validation = "none"), revision = revision, access = access)
        }, owner_only = copy), error = function(error) {
            showNotification("Could not open the saved study.", type = "error")
            NULL
        })
        if (is.null(saved)) return(invisible(FALSE))

        if (copy) {
            saved$sap$study$title <- paste(study_name(saved$sap), "(copy)")
            open_study("Copy study", saved$sap)
        } else {
            open_study("Edit study", saved$sap, id, saved$revision, saved$access, review = review)
        }
        invisible(TRUE)
    }

    observe({
        req(input$studio_nav == "studies")
        elements_updated()
        invalidateLater(2000L, session)
        study_rows(study_access_rows(user))
    })

    output$study_list <- renderUI({
        rows <- req(study_rows())
        if (nrow(rows) == 0L) return(tags$p(class = "studio-empty-state", "No studies yet."))

        group <- function(title, studies) {
            if (!nrow(studies)) return(NULL)
            tags$section(class = "mb-4", tags$h2(class = "h5", title),
                tags$ul(class = "studio-source-list", pmap(studies, \(element_id, name, access) {
                    category <- if (access == "owner") "owned" else paste0("shared_", access)
                    element_row(name, element_id, category, "private", "study")
                }))
            )
        }
        tagList(group("My studies", filter(rows, .data$access == "owner")),
                group("Shared with me", filter(rows, .data$access != "owner")))
    })

    observe({
        draft <- req(current())
        req(!is.null(draft$id), draft$access != "owner")
        invalidateLater(2000L, session)
        access <- study_access_rows(user, draft$id)$access
        active <- isTRUE(input$studio_nav %in% c("studyForm", "studyReview"))
        if (!length(access)) {
            close_study(navigate = active)
            showNotification("Your access to this study has been revoked.", type = "warning")
        } else if (!identical(access, draft$access)) {
            if (!active || !open_saved(draft$id, review = TRUE)) close_study(navigate = active)
            message <- if (access == "read") "You now have view access to the saved study." else "You now have edit access to this study."
            showNotification(message, type = "message")
        }
    })

    observeEvent(input$new_study, {
        open_study("New study", OmopSap::createSap(OmopSap::createSapStudy(""), validation = "none"))
    })
    observeEvent(input$edit_study_id, open_saved(input$edit_study_id))
    observeEvent(input$copy_study_id, open_saved(input$copy_study_id, copy = TRUE))
    observeEvent(input$review_study_id, open_saved(input$review_study_id, review = TRUE))

    observeEvent(input$import_study, {
        importing(TRUE)
        showModal(modalDialog(
            title = "Import study",
            fileInput("study_import_file", "OmopSap JSON", accept = c(".json", "application/json")),
            footer = actionButton("cancel_study_import", "Cancel", class = "btn-secondary")
        ))
    })
    observeEvent(input$cancel_study_import, {
        importing(FALSE)
        removeModal()
    })
    observeEvent(input$study_import_file, {
        req(importing())
        path <- input$study_import_file$datapath
        req(is_string(path), isTRUE(session$`@fileUploadContext`()$owns(path)))
        sap <- tryCatch(OmopSap::importSap(path, validation = "none"), error = function(error) {
            showNotification("Choose a valid OmopSap study JSON file.", type = "error")
            NULL
        })
        if (is.null(sap)) return()

        importing(FALSE)
        removeModal()
        open_study("Import study", sap)
    })

    output$study_form_title <- renderText({
        draft <- current()
        if (is.null(draft) || draft$access == "read") return("")
        draft$title
    })
    output$study_fields <- renderUI({
        draft <- current()
        if (is.null(draft) || draft$access == "read") return(NULL)
        study <- draft$sap$study
        tagList(
            textInput("study_id", "Study ID", study$study_id, width = "100%"),
            textInput("study_version", "Version", study$version, width = "100%"),
            textAreaInput("study_title", "Title", study$title, rows = 2, width = "100%"),
            textAreaInput("study_authors", "Authors (one per line)", paste(study$authors, collapse = "\n"),
                          rows = 2, width = "100%"),
            textAreaInput("study_description", "Description", study$description, rows = 4, width = "100%")
        )
    })
    study_from_form <- function() {
        sap <- req(study_sap())
        authors <- input$study_authors
        req(all(map_lgl(list(input$study_id, input$study_version, input$study_title,
                             authors, input$study_description), is_string)))
        # Preserve the original author vector when a file is imported as written.
        if (identical(authors, paste(sap$study$authors, collapse = "\n"))) {
            authors <- sap$study$authors
        } else {
            authors <- trimws(strsplit(authors, "\n", fixed = TRUE)[[1L]])
            authors <- authors[nzchar(authors)]
        }
        study <- tryCatch(OmopSap::newSapStudy(list(
            study_id = input$study_id, title = input$study_title, authors = authors,
            version = input$study_version, description = input$study_description
        ), sapSchemaVersion = sap$sap_schema_version), error = function(error) {
            showNotification(conditionMessage(error), type = "error")
            NULL
        })
        if (is.null(study)) return(NULL)
        sap$study <- study
        sap
    }

    observeEvent(input$review_study, {
        req(input$studio_nav == "studyForm")
        sap <- study_from_form()
        if (is.null(sap)) return()
        reviewed(sap)
        nav_select("studio_nav", selected = "studyReview")
    })
    observeEvent(input$back_to_study_draft, {
        req(current()$access %in% c("owner", "write"))
        reviewed(NULL)
        nav_select("studio_nav", selected = "studyForm")
    })
    observeEvent(input$back_from_study_review, close_study())

    problems <- reactive(study_review_problems(req(reviewed())))
    output$study_review_checks <- renderUI({
        if (is.null(reviewed())) return(NULL)
        issues <- problems()
        if (!length(issues)) {
            return(tags$div(class = "alert alert-success", role = "status", "No reference issues found."))
        }
        tags$div(class = "alert alert-warning", role = "alert",
            tags$strong(if (current()$access == "owner") "Resolve these references before exporting the study." else "References needing attention"),
            tags$ul(class = "mb-0 mt-2", map(issues, tags$li))
        )
    })
    output$study_review_preview <- renderUI({
        sap <- reviewed()
        if (!is.null(sap)) study_review_document(sap)
    })
    output$study_review_navigation <- renderUI({
        draft <- current()
        if (is.null(draft) || is.null(reviewed())) return(NULL)
        if (draft$access == "read") {
            actionButton("back_from_study_review", "Back to studies", class = "btn-outline-secondary")
        } else {
            actionButton("back_to_study_draft", "Back to draft", class = "btn-outline-secondary")
        }
    })
    output$study_review_exports <- renderUI({
        if (is.null(reviewed()) || !identical(current()$access, "owner") || length(problems())) return(NULL)
        tagList(
            if (!is.null(study_pdf_browser())) {
                downloadButton("study_review_pdf", "Download PDF", class = "btn-outline-primary")
            } else {
                tags$span(class = "form-text", "PDF export requires Chrome or Chromium on the app host.")
            },
            downloadButton("study_review_json", "Download JSON", class = "btn-outline-primary")
        )
    })
    for (name in c("study_form_title", "study_fields", "study_contents", "study_review_preview",
                   "study_review_checks", "study_review_navigation", "study_review_exports")) {
        outputOptions(output, name, suspendWhenHidden = FALSE)
    }
    study_download <- function(type, content_type) {
        downloadHandler(
            filename = function() paste0(gsub("[/\\\\[:cntrl:]]", "_", study_name(req(reviewed()))), ".", type),
            contentType = content_type,
            content = function(file) {
                draft <- req(current())
                req(draft$access == "owner", is.null(draft$id) || identical(study_access_rows(user, draft$id)$access, "owner"))
                export_study_review(req(reviewed()), file, type)
            }
        )
    }
    output$study_review_pdf <- study_download("pdf", "application/pdf")
    output$study_review_json <- study_download("json", "application/json")

    observeEvent(input$save_study, {
        req(input$studio_nav == "studyForm")
        draft <- req(current())
        sap <- study_from_form()
        if (is.null(sap)) return()

        saved <- tryCatch({
            save_study(sap, user, draft$id, draft$revision)
            TRUE
        }, element_access_denied = function(error) {
            showNotification(conditionMessage(error), type = "error")
            FALSE
        }, study_conflict = function(error) {
            showNotification(conditionMessage(error), type = "error")
            FALSE
        }, error = function(error) {
            showNotification("Could not save the study. Check the database and storage, then try again.", type = "error")
            FALSE
        })
        if (!saved) return()

        elements_updated(elements_updated() + 1L)
        close_study()
        showNotification("Study draft saved.", type = "message")
    })
    observeEvent(input$back_to_studies, close_study())
}

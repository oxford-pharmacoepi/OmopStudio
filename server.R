
server <- function(input, output, session) {
  if (hosted) {
    # Shiny also uses these proxy credentials to bind uploads and downloads to the session user.
    user <- session$user
    if (!is_string(user) || !grepl("^[A-Za-z0-9._:-]{1,255}$", user)) {
      session$close()
      return(invisible(NULL))
    }
    username <- session$request$HTTP_X_OMOPSTUDIO_USERNAME %||% "HDS account"
    register_hds_user(user, username)
  } else {
    user <- development_user
  }

  elements_updated <- reactiveVal(0L)
  element_share_server(input, output, session, user, elements_updated)
  study_server(input, output, session, user, elements_updated)

  library_tabs <- element_tabs[names(element_tabs) != "study"]
  library_preview <- reactiveVal(NULL)
  current_data_source <- reactiveVal(NULL)
  current_codelist <- reactiveVal(NULL)
  current_cohort <- reactiveVal(NULL)
  cohort_inclusions <- reactiveVal(list())
  current_inclusion <- reactiveVal(NULL)
  pending_delete <- reactiveVal(NULL)
  import_dialog_open <- reactiveVal(FALSE)
  cohort_import_open <- reactiveVal(FALSE)

  register_element_downloads <- function(elements, type, label) {
    pwalk(select(elements, "element_id", "name"), \(element_id, name) {
      filename <- paste0(gsub("[/\\\\[:cntrl:]]", "_", name), ".json")
      output[[paste0("export_", type, "_", element_id)]] <- downloadHandler(
        filename = filename,
        contentType = "application/json",
        content = function(file) {
          with_element_file(type, element_id, user, \(path, row) {
            if (!suppressWarnings(file.copy(path, file))) cli_abort("Could not export the saved {label}.")
          })
        }
      )
    })
  }

  library_rows <- imap(library_tabs, \(tab, type) {
    rows <- reactiveVal(NULL)
    observe({
      req(input$studio_nav %in% c(tab, if (type %in% c("cohort", "codelist")) "cohortForm"))
      elements_updated()
      invalidateLater(2000L, session)
      rows(element_access_rows(user, type))
    })
    output[[paste0(type, "_sections")]] <- renderUI({
      visible <- req(rows())
      if (type %in% c("data_source", "cohort")) register_element_downloads(visible, type, gsub("_", " ", type))
      element_sections(visible, type)
    })
    rows
  })

  read_library_item <- function(type, id, edit = FALSE) {
    allowed <- if (edit) c("owner", "write") else c("owner", "read", "write")
    tryCatch(with_element_file(type, id, user, \(path, row) {
      contents <- switch(type,
        data_source = read_json(path, simplifyVector = TRUE),
        cohort = read_cohort(path),
        codelist = newCodelistWithDetails(read_json(path, simplifyVector = TRUE))
      )
      list(contents = contents, name = row$name[[1L]], visibility = row$visibility[[1L]], role = row$role[[1L]])
    }, allowed), element_access_denied = function(error) {
      showNotification(conditionMessage(error), type = "error")
      NULL
    }, error = function(error) {
      showNotification("Could not open the saved item.", type = "error")
      NULL
    })
  }

  open_library_view <- function(type, id) {
    saved <- read_library_item(type, id)
    if (is.null(saved)) return(FALSE)
    library_preview(list(type = type, id = id, title = saved$name, contents = saved$contents[[1L]]))
    nav_select("studio_nav", selected = "libraryView")
    TRUE
  }

  iwalk(library_tabs, \(tab, type) {
    event <- paste0("view_", type, "_id")
    observeEvent(input[[event]], {
      req(input$studio_nav == tab)
      open_library_view(type, input[[event]])
    })
  })
  output$library_view_title <- renderText({
    library_preview()$title %||% ""
  })
  output$library_view_body <- renderUI({
    preview <- library_preview()
    if (is.null(preview)) return(NULL)
    tags$article(class = "study-review", switch(preview$type,
      data_source = review_data_source(preview$contents),
      cohort = review_cohort(preview$contents),
      codelist = study_review_codelist(list(type = "codelist", content = preview$contents), expanded = FALSE)
    ))
  })
  outputOptions(output, "library_view_title", suspendWhenHidden = FALSE)
  outputOptions(output, "library_view_body", suspendWhenHidden = FALSE)
  observeEvent(input$back_from_library_view, {
    preview <- req(library_preview())
    library_preview(NULL)
    nav_select("studio_nav", selected = library_tabs[[preview$type]])
  })

  # Cohorts ----
  cohort_types <- cohort_type_choices("cohort")
  inclusion_types <- cohort_type_choices("cohort_inclusion")

  cohort_choices <- reactive({
    form <- req(current_cohort())
    req(library_rows$cohort()) |>
      add_count(.data$name) |>
      filter(.data$n == 1L, !.data$element_id %in% .env$form$id) |>
      arrange(.data$name) |>
      pull("name")
  })

  codelist_choices <- reactive({
    req(library_rows$codelist()) |>
      add_count(.data$name) |>
      filter(.data$n == 1L) |>
      arrange(.data$name) |>
      pull("name")
  })

  open_cohort <- function(title, name = "", cohort = list(), id = NULL,
                          visibility = "private", can_change_visibility = TRUE) {
    cohort_inclusions(unclass(cohort$inclusions %||% list()))
    current_cohort(list(
      title = title, name = name, base = cohort$base_cohort, id = id,
      visibility = visibility, can_change_visibility = can_change_visibility
    ))
    nav_select("studio_nav", selected = "cohortForm")
  }

  observeEvent(input$new_cohort, {
    open_cohort("New cohort")
  })

  observeEvent(input$import_cohort, {
    cohort_import_open(TRUE)
    showModal(modalDialog(
      title = "Import cohort",
      fileInput("cohort_import_file", "Cohort JSON", accept = c(".json", "application/json")),
      footer = actionButton("cancel_cohort_import", "Cancel", class = "btn-secondary")
    ))
  })

  observeEvent(input$cancel_cohort_import, {
    cohort_import_open(FALSE)
    removeModal()
  })

  observeEvent(input$cohort_import_file, {
    req(cohort_import_open())
    path <- input$cohort_import_file$datapath
    req(is_string(path), isTRUE(session$`@fileUploadContext`()$owns(path)))

    cohort <- tryCatch(read_cohort(path), error = function(error) {
      showNotification("Could not import the file. Choose a JSON export containing one cohort.", type = "error")
      NULL
    })
    if (is.null(cohort)) return()

    cohort_import_open(FALSE)
    removeModal()
    open_cohort("Import cohort", names(cohort)[[1L]], cohort[[1L]])
  })

  open_saved_cohort <- function(id, copy = FALSE) {
    req(input$studio_nav == "cohorts", is_string(id))
    saved <- read_library_item("cohort", id, edit = !copy)
    if (is.null(saved)) return()

    cohort <- saved$contents
    name <- names(cohort)[[1L]]
    if (copy) {
      open_cohort("Copy cohort", paste(name, "(copy)"), cohort[[1L]])
    } else {
      open_cohort("Edit cohort", name, cohort[[1L]], id, saved$visibility, saved$role == "owner")
    }
  }

  observeEvent(input$edit_cohort_id, {
    open_saved_cohort(input$edit_cohort_id)
  })

  observeEvent(input$copy_cohort_id, {
    open_saved_cohort(input$copy_cohort_id, copy = TRUE)
  })

  output$cohort_form_title <- renderText({
    current_cohort()$title %||% ""
  })

  output$cohort_details <- renderUI({
    form <- current_cohort()
    if (is.null(form)) return(NULL)
    tagList(
      textInput("cohort_name", "Cohort name *", value = form$name, width = "100%"),
      if (form$can_change_visibility) {
        selectInput(
          "cohort_visibility", "Visibility", choices = set_names(names(visibility_options), visibility_options),
          selected = form$visibility, selectize = FALSE, width = "100%"
        )
      } else {
        tags$div(
          tags$div(class = "form-label", "Visibility"),
          visibility_options[[form$visibility]]
        )
      },
      selectInput(
        "cohort_type", "Base cohort type", choices = cohort_types,
        selected = form$base$cohort_type %||% "denominator", selectize = FALSE, width = "100%"
      )
    )
  })

  output$cohort_base_fields <- renderUI({
    form <- current_cohort()
    if (is.null(form)) return(NULL)
    type <- input$cohort_type
    req(is_string(type), type %in% cohort_types)
    values <- if (identical(form$base$cohort_type, type)) form$base else list()
    cohort_field_controls(
      cohort_fields("cohort", type), values, paste0("cohort_base_", type, "_"),
      cohort_choices(), codelist_choices()
    )
  })

  inclusion_button <- function(action, index, label, glyph, available = TRUE) {
    tags$button(
      type = "button", class = "btn btn-sm btn-outline-secondary",
      title = label, `aria-label` = paste(label, "criterion", index),
      disabled = if (!available) NA,
      `data-action` = action, `data-index` = index,
      onclick = paste0(
        "Shiny.setInputValue('cohort_inclusion_action', ",
        "{action: this.dataset.action, index: Number(this.dataset.index)}, {priority: 'event'});"
      ),
      icon(glyph)
    )
  }

  output$cohort_inclusions <- renderUI({
    req(current_cohort())
    items <- cohort_inclusions()
    if (length(items) == 0L) return(tags$div("No inclusion criteria yet."))

    tags$ol(class = "studio-source-list", imap(items, \(item, index) {
      tags$li(
        class = "studio-source-row",
        tags$span(class = "studio-source-name", paste0(index, ". ", cohort_inclusion_summary(item))),
        tags$div(
          class = "studio-source-actions",
          inclusion_button("edit", index, "Edit", "pen-to-square"),
          inclusion_button("copy", index, "Copy", "copy"),
          inclusion_button("up", index, "Move up", "arrow-up", index > 1L),
          inclusion_button("down", index, "Move down", "arrow-down", index < length(items)),
          inclusion_button("remove", index, "Remove", "xmark")
        )
      )
    }))
  })

  open_inclusion <- function(index = NULL, item = list()) {
    current_inclusion(list(index = index, item = item))
    showModal(modalDialog(
      title = if (is.null(index)) "Add inclusion criterion" else "Edit inclusion criterion",
      fade = FALSE,
      selectInput("cohort_inclusion_type", "Criterion type", choices = inclusion_types,
                  selected = item$inclusion_type, selectize = FALSE, width = "100%"),
      uiOutput("cohort_inclusion_fields"),
      footer = tagList(
        actionButton("cancel_cohort_inclusion", "Cancel", class = "btn-secondary"),
        actionButton("save_cohort_inclusion", "Save criterion", class = "btn-primary")
      )
    ))
  }

  observeEvent(input$add_cohort_inclusion, {
    req(input$studio_nav == "cohortForm", current_cohort(), is.null(current_inclusion()))
    open_inclusion()
  })

  observeEvent(input$cohort_inclusion_action, {
    req(input$studio_nav == "cohortForm", current_cohort(), is.null(current_inclusion()))
    items <- cohort_inclusions()
    choice <- input$cohort_inclusion_action
    req(is.list(choice))
    action <- choice$action
    index <- choice$index
    req(is_string(action), is.numeric(index), length(index) == 1L, index %in% seq_along(items))

    if (action == "edit") {
      open_inclusion(index, items[[index]])
    } else if (action == "copy") {
      cohort_inclusions(append(items, items[index], after = index))
    } else if (action == "remove") {
      cohort_inclusions(items[-index])
    } else if (action %in% c("up", "down")) {
      position <- index + if (action == "up") -1L else 1L
      req(position %in% seq_along(items))
      items[c(index, position)] <- items[c(position, index)]
      cohort_inclusions(items)
    }
  })

  output$cohort_inclusion_fields <- renderUI({
    editor <- req(current_inclusion())
    type <- input$cohort_inclusion_type
    req(is_string(type), type %in% inclusion_types)
    values <- if (identical(editor$item$inclusion_type, type)) editor$item else list()
    cohort_field_controls(cohort_fields("cohort_inclusion", type), values, paste0("cohort_inclusion_", type, "_"))
  })

  observeEvent(input$cancel_cohort_inclusion, {
    current_inclusion(NULL)
    removeModal()
  })

  observeEvent(input$save_cohort_inclusion, {
    req(input$studio_nav == "cohortForm", current_cohort())
    editor <- req(current_inclusion())
    type <- input$cohort_inclusion_type
    req(is_string(type), type %in% inclusion_types)

    item <- tryCatch({
      fields <- cohort_fields("cohort_inclusion", type)
      values <- cohort_field_values(fields, input, paste0("cohort_inclusion_", type, "_"))
      OmopSap::newSapCohortInclusion(c(list(inclusion_type = type), values))[[1L]]
    }, error = function(error) {
      showNotification(conditionMessage(error), type = "error")
      NULL
    })
    if (is.null(item)) return()

    items <- cohort_inclusions()
    items[[editor$index %||% (length(items) + 1L)]] <- item
    cohort_inclusions(items)
    current_inclusion(NULL)
    removeModal()
  })

  observeEvent(input$back_to_cohorts, {
    current_cohort(NULL)
    nav_select("studio_nav", selected = "cohorts")
  })

  observe({
    req(input$studio_nav == "cohortForm", is.null(current_inclusion()))
    form <- req(current_cohort())
    name <- input$cohort_name
    if (!is_string(name) || !nzchar(trimws(name))) {
      showNotification("Enter a cohort name.", type = "error")
      return()
    }
    name <- trimws(name)
    type <- input$cohort_type
    req(is_string(type), type %in% cohort_types)
    visibility <- if (form$can_change_visibility) {
      choice <- input$cohort_visibility
      req(is_string(choice), choice %in% names(visibility_options))
      choice
    }

    cohort <- tryCatch({
      fields <- cohort_fields("cohort", type)
      values <- cohort_field_values(fields, input, paste0("cohort_base_", type, "_"))
      if (identical(values$target_cohort, name)) cli_abort("Choose a different cohort as the target.")
      if (!is.null(values$target_cohort) && !values$target_cohort %in% c(cohort_choices(), form$base$target_cohort)) {
        cli_abort("Choose an available target cohort.")
      }
      if (!is.null(values$concept_set) && !values$concept_set %in% c(codelist_choices(), form$base$concept_set)) {
        cli_abort("Choose an available codelist.")
      }
      item <- list(base_cohort = c(list(cohort_type = type), values), inclusions = cohort_inclusions())
      OmopSap::newSapCohort(set_names(list(item), name))
    }, error = function(error) {
      showNotification(conditionMessage(error), type = "error")
      NULL
    })
    if (is.null(cohort)) return()

    saved <- tryCatch({
      save_element(cohort, "cohort", form$id, user, name, visibility)
      TRUE
    }, error = function(error) {
      showNotification("Could not save the cohort. Check the database and storage, then try again.", type = "error")
      FALSE
    })
    if (!saved) return()

    current_cohort(NULL)
    elements_updated(elements_updated() + 1)
    nav_select("studio_nav", selected = "cohorts")
    showNotification("Cohort saved.", type = "message")
  }) |>
    bindEvent(input$save_cohort, input$save_cohort_top, ignoreInit = TRUE)

  # Codelists ----

  review_codelists <- function(x, title, rename = FALSE, id = NULL) {
    current_codelist(list(x = x, title = title, rename = rename, id = id))
    showModal(modalDialog(
      title = title,
      fade = FALSE,
      if (rename) {
        textInput("codelist_name", "Name", value = names(x)[[1L]])
      } else {
        tags$ul(map(names(x), tags$li))
      },
      if (!is.null(id)) {
        textAreaInput("codelist_codes", "Concept IDs", paste(x[[1L]]$concept_id, collapse = "\n"),
                      rows = 7, width = "100%")
      },
      footer = tagList(
        actionButton("cancel_codelist", "Cancel", class = "btn-secondary"),
        actionButton("save_codelist", "Save", class = "btn-primary")
      )
    ))
  }

  observeEvent(input$import_codelist, {
    current_codelist(list(uploading = TRUE))
    showModal(modalDialog(
      title = "Import codelists",
      fade = FALSE,
      fileInput("codelist_import_file", "Codelist files", accept = c(".csv", ".json"), multiple = TRUE),
      footer = actionButton("cancel_codelist", "Cancel", class = "btn-secondary")
    ))
  })

  observeEvent(input$codelist_import_file, {
    req(isTRUE(current_codelist()$uploading))
    file <- input$codelist_import_file
    req(all(session$`@fileUploadContext`()$owns(file$datapath)))

    x <- tryCatch(
      read_codelist_upload(file$datapath, file$name),
      error = function(error) {
        print(error)
        showNotification("Could not import the selected files. Check their formats and concept IDs.", type = "error")
        NULL
      }
    )
    if (is.null(x)) return()
    review_codelists(x, "Import codelists")
  })

  open_saved_codelist <- function(id, copy = FALSE) {
    req(input$studio_nav == "codelists", is_string(id))
    saved <- read_library_item("codelist", id, edit = !copy)
    if (is.null(saved)) return()
    x <- saved$contents
    if (copy) {
      review_codelists(x, "Copy codelist", rename = length(x) == 1L)
    } else {
      if (length(x) != 1L) {
        showNotification("Choose a codelist with one saved definition to edit.", type = "error")
        return()
      }
      review_codelists(x, "Edit codelist", rename = TRUE, id = id)
    }
  }

  observeEvent(input$copy_codelist_id, {
    open_saved_codelist(input$copy_codelist_id, copy = TRUE)
  })

  observeEvent(input$edit_codelist_id, {
    open_saved_codelist(input$edit_codelist_id)
  })

  observeEvent(input$cancel_codelist, {
    current_codelist(NULL)
    removeModal()
  })

  observeEvent(input$save_codelist, {
    req(input$studio_nav == "codelists")
    draft <- current_codelist()
    x <- req(draft$x)
    if (draft$rename) {
      name <- trimws(input$codelist_name %||% "")
      if (!is_string(name) || !nzchar(name)) {
        showNotification("Enter a codelist name.", type = "error")
        return()
      }
      names(x) <- name
    }
    if (!is.null(draft$id)) {
      codes <- tryCatch(edit_codelist_codes(x[[1L]], input$codelist_codes), error = function(error) {
        showNotification("Could not update the concept IDs. Check the IDs and vocabulary.", type = "error")
        NULL
      })
      if (is.null(codes)) return()
      x[[1L]] <- codes
    }

    saved <- imap_lgl(x, \(codes, name) {
      tryCatch({
        save_element(
          x = set_names(list(codes), name), type = "codelist", id = draft$id,
          user = user, name = name, visibility = if (is.null(draft$id)) "private"
        )
        TRUE
      }, error = function(error) FALSE)
    })
    if (any(saved)) elements_updated(elements_updated() + 1)

    if (!all(saved)) {
      if (is.null(draft$id) && any(saved)) review_codelists(x[!saved], draft$title, draft$rename)
      showNotification(
        if (!is.null(draft$id)) "Could not save this codelist. Check your access and try again."
        else paste0("Saved ", sum(saved), " of ", length(x), " codelists. Retry to save the remaining codelists."),
        type = "error"
      )
      return()
    }

    current_codelist(NULL)
    removeModal()
    showNotification(if (length(x) == 1L) "Codelist saved." else paste(length(x), "codelists saved."), type = "message")
  })

  open_new_data_source <- function(source = list(), title = "New data source") {
    current_data_source(list(
      id = NULL, source = source, title = title,
      visibility = "private", can_change_visibility = TRUE
    ))
    nav_select("studio_nav", selected = "dataSourceForm")
  }

  observeEvent(input$new_data_source, {
    open_new_data_source()
  })

  observeEvent(input$import_data_source, {
    import_dialog_open(TRUE)
    showModal(modalDialog(
      title = "Import data source",
      fileInput("data_source_import_file", "Data source JSON", accept = c(".json", "application/json")),
      footer = actionButton("cancel_data_source_import", "Cancel", class = "btn-secondary")
    ))
  })

  observeEvent(input$cancel_data_source_import, {
    import_dialog_open(FALSE)
    removeModal()
  })

  observeEvent(input$data_source_import_file, {
    req(import_dialog_open())
    path <- input$data_source_import_file$datapath
    req(isTRUE(session$`@fileUploadContext`()$owns(path)))

    source <- tryCatch({
      sources <- read_data_sources(path)
      if (length(sources) != 1L) {
        cli_abort("Choose a JSON export containing one data source.")
      }
      sources[[1L]]
    }, error = function(error) {
      showNotification("Could not import the file. Choose a JSON export containing one data source.", type = "error")
      NULL
    })
    if (is.null(source)) return()

    import_dialog_open(FALSE)
    removeModal()
    open_new_data_source(source, title = "Import data source")
  })

  open_saved_data_source <- function(source_id, copy = FALSE) {
    req(input$studio_nav == "dataSources", is_string(source_id))
    saved <- read_library_item("data_source", source_id, edit = !copy)
    if (is.null(saved)) return()

    current_data_source(list(
      id = if (copy) NULL else source_id,
      source = saved$contents[[1L]],
      title = if (copy) "Copy data source" else "Edit data source",
      visibility = if (copy) "private" else saved$visibility,
      can_change_visibility = copy || saved$role == "owner"
    ))
    nav_select("studio_nav", selected = "dataSourceForm")
  }

  observeEvent(input$edit_data_source_id, {
    open_saved_data_source(input$edit_data_source_id)
  })

  observeEvent(input$copy_data_source_id, {
    open_saved_data_source(input$copy_data_source_id, copy = TRUE)
  })

  confirm_delete <- function(id, type, label) {
    req(is_string(id))
    source <- db$elements |>
      filter(
        .data$element_type == .env$type,
        .data$element_id == .env$id,
        .data$owner_id == .env$user
      ) |>
      select("name") |>
      collect()

    if (nrow(source) == 0L) {
      showNotification(paste0("You can only delete a ", label, " you own."), type = "error")
      return()
    }

    pending_delete(list(id = id, type = type, label = label))
    showModal(modalDialog(
      title = paste0("Delete ", label, "?"),
      fade = FALSE,
      tags$p("Delete ", tags$strong(source$name[[1L]]), "?"),
      tags$p(paste0("This action is permanent. The ", label, " cannot be recovered after deletion.")),
      footer = tagList(
        actionButton("cancel_delete_element", "Cancel", class = "btn-secondary"),
        actionButton("confirm_delete_element", "Delete permanently", class = "btn-danger")
      )
    ))
  }

  observeEvent(input$delete_data_source_id, {
    confirm_delete(input$delete_data_source_id, "data_source", "data source")
  })

  observeEvent(input$delete_codelist_id, {
    confirm_delete(input$delete_codelist_id, "codelist", "codelist")
  })

  observeEvent(input$delete_cohort_id, {
    confirm_delete(input$delete_cohort_id, "cohort", "cohort")
  })

  observeEvent(input$cancel_delete_element, {
    pending_delete(NULL)
    removeModal()
  })

  observeEvent(input$confirm_delete_element, {
    element <- req(pending_delete())
    pending_delete(NULL)
    removeModal()

    deleted <- tryCatch({
      delete_element(type = element$type, id = element$id, user = user)
      TRUE
    }, error = function(error) {
      showNotification("Could not complete deletion. Check database access and file storage.", type = "error")
      FALSE
    })

    elements_updated(elements_updated() + 1)
    if (deleted) showNotification(paste(tools::toTitleCase(element$label), "permanently deleted."), type = "message")
  })

  output$data_source_form_title <- renderText({
    current_data_source()$title %||% ""
  })

  output$data_source_form <- renderUI({
    form <- current_data_source()
    if (is.null(form)) return(NULL)
    tagList(
      if (form$can_change_visibility) {
        selectInput(
          "data_source_visibility",
          "Visibility",
          choices = set_names(names(visibility_options), visibility_options),
          selected = form$visibility,
          selectize = FALSE,
          width = "240px"
        )
      } else {
        tags$div(
          class = "mb-3",
          tags$div(class = "form-label", "Visibility"),
          visibility_options[[form$visibility]]
        )
      },
      data_source_form(form$source)
    )
  })

  observeEvent(input$studio_nav, {
    if (input$studio_nav != "dataSourceForm") current_data_source(NULL)
    if (input$studio_nav != "libraryView") library_preview(NULL)
    if (input$studio_nav != "codelists" && !is.null(current_codelist())) {
      current_codelist(NULL)
      removeModal()
    }
    if (input$studio_nav != "cohortForm") {
      current_cohort(NULL)
      cohort_inclusions(list())
      if (!is.null(current_inclusion())) {
        current_inclusion(NULL)
        removeModal()
      }
    }
  }, priority = 10)

  observe({
    tab <- req(input$studio_nav)
    item <- switch(tab,
      libraryView = library_preview(),
      dataSourceForm = list(type = "data_source", id = current_data_source()$id),
      cohortForm = list(type = "cohort", id = current_cohort()$id),
      codelists = list(type = "codelist", id = current_codelist()$id)
    )
    req(!is.null(item$id))
    invalidateLater(2000L, session)
    roles <- unname(element_roles[element_access_rows(user, item$type, item$id)$access])
    if (any(roles %in% c("owner", "write")) || (tab == "libraryView" && length(roles))) return()

    switch(tab,
      libraryView = library_preview(NULL),
      dataSourceForm = current_data_source(NULL),
      cohortForm = {
        current_cohort(NULL)
        cohort_inclusions(list())
        if (!is.null(current_inclusion())) removeModal()
        current_inclusion(NULL)
      },
      codelists = {
        current_codelist(NULL)
        removeModal()
      }
    )
    if (length(roles) && open_library_view(item$type, item$id)) {
      showNotification("You now have view access to the saved item.", type = "message")
    } else {
      nav_select("studio_nav", selected = library_tabs[[item$type]])
      showNotification("Your access to this item has been revoked.", type = "warning")
    }
  })
  for (name in c("data_source_form_title", "data_source_form", "cohort_form_title", "cohort_details",
                 "cohort_base_fields", "cohort_inclusions", "cohort_inclusion_fields")) {
    outputOptions(output, name, suspendWhenHidden = FALSE)
  }

  observeEvent(input$back_to_data_sources, {
    current_data_source(NULL)
    nav_select("studio_nav", selected = "dataSources")
  })

  observe({
    req(input$studio_nav == "dataSourceForm")
    form <- req(current_data_source())
    visibility <- if (form$can_change_visibility) {
      choice <- input$data_source_visibility
      req(is_string(choice), choice %in% names(visibility_options))
      choice
    }

    arguments <- data_source_arguments(input)

    if (is.null(arguments$dataSourceName) || is.null(arguments$dataSourceAcronym)) {
      showNotification("Enter a data source name and acronym.", type = "error")
      return()
    }

    x <- tryCatch(
      do.call(OmopSap::createSapDataSource, arguments),
      error = function(error) {
        showNotification(conditionMessage(error), type = "error")
        NULL
      }
    )
    if (is.null(x)) return()

    saved <- tryCatch({
      save_element(
        x = x,
        type = "data_source",
        id = form$id,
        user = user,
        name = paste0(arguments$dataSourceName, " (", arguments$dataSourceAcronym, ")"),
        visibility = visibility
      )
      TRUE
    }, error = function(error) {
      showNotification(
        "Could not save the data source. Check the database and storage, then try again.",
        type = "error"
      )
      FALSE
    })
    if (!saved) return()

    current_data_source(NULL)
    elements_updated(elements_updated() + 1)
    nav_select("studio_nav", selected = "dataSources")
    showNotification("Data source saved.", type = "message")
  }) |>
    bindEvent(input$save_data_source, input$save_data_source_top, ignoreInit = TRUE)
}

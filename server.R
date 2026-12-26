
server <- function(input, output, session) {
  elements_updated <- reactiveVal(0)
  current_data_source <- reactiveVal(NULL)
  current_codelist <- reactiveVal(NULL)
  pending_delete <- reactiveVal(NULL)
  import_dialog_open <- reactiveVal(FALSE)

  output$data_source_sections <- renderUI({
    elements_updated()
    access <- visible_element(user, "data_source")
    data_sources <- visible_element_rows("data_source", access)

    pwalk(select(data_sources, "element_id", "name"), \(element_id, name) {
      filename <- paste0(gsub("[/\\\\[:cntrl:]]", "_", name), ".json")
      output[[paste0("export_data_source_", element_id)]] <- downloadHandler(
        filename = filename,
        contentType = "application/json",
        content = function(file) {
          access <- visible_element(user, "data_source")
          if (!element_id %in% unlist(access, use.names = FALSE)) {
            cli_abort("You do not have permission to export this data source.")
          }
          path <- here("storage", "data_source", paste0(element_id, ".json"))
          if (!suppressWarnings(file.copy(path, file))) {
            cli_abort("Could not export the saved data source.")
          }
        }
      )
    })

    element_sections(data_sources, access, "data_source")
  })

  output$codelist_sections <- renderUI({
    elements_updated()
    access <- visible_element(user, "codelist")
    element_sections(visible_element_rows("codelist", access), access, "codelist")
  })

  review_codelists <- function(x, title, rename = FALSE) {
    current_codelist(list(x = x, title = title, rename = rename))
    showModal(modalDialog(
      title = title,
      fade = FALSE,
      if (rename) {
        textInput("codelist_name", "Name", value = names(x)[[1L]])
      } else {
        tags$ul(map(names(x), tags$li))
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

  observeEvent(input$copy_codelist_id, {
    id <- input$copy_codelist_id
    req(is_string(id))
    access <- visible_element(user, "codelist")
    if (!id %in% unlist(access, use.names = FALSE)) {
      showNotification("You do not have permission to copy this codelist.", type = "error")
      return()
    }

    x <- tryCatch(
      newCodelistWithDetails(read_json(here("storage", "codelist", paste0(id, ".json")), simplifyVector = TRUE)),
      error = function(error) {
        showNotification("Could not open the saved codelist.", type = "error")
        NULL
      }
    )
    if (is.null(x)) return()
    review_codelists(x, "Copy codelist", rename = length(x) == 1L)
  })

  observeEvent(input$cancel_codelist, {
    current_codelist(NULL)
    removeModal()
  })

  observeEvent(input$save_codelist, {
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

    saved <- imap_lgl(x, \(codes, name) {
      tryCatch({
        save_element(
          x = set_names(list(codes), name), type = "codelist", id = NULL,
          user = user, name = name, visibility = "private"
        )
        TRUE
      }, error = function(error) FALSE)
    })
    if (any(saved)) elements_updated(elements_updated() + 1)

    if (!all(saved)) {
      review_codelists(x[!saved], draft$title, draft$rename)
      showNotification(
        paste0("Saved ", sum(saved), " of ", length(x), " codelists. Retry to save the remaining codelists."),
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
      sources <- read_json(path, simplifyVector = TRUE)
      if (!is.list(sources) || length(sources) != 1L) {
        cli_abort("Choose a JSON export containing one data source.")
      }
      # The JSON representation of a missing text value reads back as logical NA.
      sources <- map_depth(sources, 3L, \(value) if (identical(value, NA)) NA_character_ else value)
      newSapDataSource(sources)[[1L]]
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
    req(is_string(source_id))
    access <- visible_element(user, "data_source")
    allowed_ids <- if (copy) {
      unlist(access, use.names = FALSE)
    } else {
      c(access$owned, access$shared_write, access$public_write)
    }
    if (!source_id %in% allowed_ids) {
      showNotification("You do not have permission for this action.", type = "error")
      return()
    }

    source <- tryCatch(
      read_json(here("storage", "data_source", paste0(source_id, ".json")), simplifyVector = TRUE)[[1L]],
      error = function(error) {
        showNotification("Could not open the saved data source.", type = "error")
        NULL
      }
    )
    if (is.null(source)) return()

    visibility <- if (copy) {
      "private"
    } else {
      db$elements |>
        filter(.data$element_type == "data_source", .data$element_id == .env$source_id) |>
        pull("visibility")
    }
    req(visibility)

    current_data_source(list(
      id = if (copy) NULL else source_id,
      source = source,
      title = if (copy) "Copy data source" else "Edit data source",
      visibility = visibility,
      can_change_visibility = copy || source_id %in% access$owned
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
    form <- req(current_data_source())
    form$title
  })

  output$data_source_form <- renderUI({
    form <- req(current_data_source())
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
  }, priority = 10)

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

    arguments <- data_source_schema |>
      unlist(use.names = FALSE) |>
      set_names() |>
      map(\(field) {
        value <- trimws(input[[field]] %||% "")
        if (isTRUE(nzchar(value, keepNA = TRUE))) value else NULL
      })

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

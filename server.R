
server <- function(input, output, session) {
  data_sources_updated <- reactiveVal(0)
  current_data_source <- reactiveVal(NULL)
  pending_delete <- reactiveVal(NULL)
  import_dialog_open <- reactiveVal(FALSE)

  output$data_source_sections <- renderUI({
    data_sources_updated()
    access <- visible_element(user, "data_source")
    visible_ids <- unlist(access, use.names = FALSE)
    data_sources <- db$elements |>
      filter(
        .data$element_type == "data_source",
        .data$element_id %in% .env$visible_ids
      ) |>
      select("element_id", "name", "visibility") |>
      collect()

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

    section_names <- c(
      owned = "Owned by me",
      shared_write = "Shared with write access",
      public_write = "Public with write access",
      shared_read = "Shared with read access",
      public_read = "Public with read access"
    )

    section_names |>
      imap(\(title, access_type) {
        source_ids <- access[[access_type]]
        sources <- data_sources |>
          filter(.data$element_id %in% source_ids)

        tags$details(
          class = "studio-source-group",
          open = if (access_type == "owned") "open" else NULL,
          tags$summary(
            tags$span(class = "studio-section-title", title),
            tags$span(class = "studio-section-count", paste0("(", nrow(sources), ")"))
          ),
          if (nrow(sources) == 0) {
            tags$p(class = "studio-empty-state", "No data sources in this section.")
          } else {
            tags$ul(
              class = "studio-source-list",
              pmap(
                list(sources$name, sources$element_id, sources$visibility),
                \(name, id, visibility) data_source_row(name, id, access_type, visibility)
              )
            )
          }
        )
      })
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

  observeEvent(input$delete_data_source_id, {
    source_id <- input$delete_data_source_id
    req(is_string(source_id))
    source <- db$elements |>
      filter(
        .data$element_type == "data_source",
        .data$element_id == .env$source_id,
        .data$owner_id == .env$user
      ) |>
      select("name") |>
      collect()

    if (nrow(source) == 0L) {
      showNotification("You can only delete a data source you own.", type = "error")
      return()
    }

    pending_delete(source_id)
    showModal(modalDialog(
      title = "Delete data source?",
      tags$p("Delete ", tags$strong(source$name[[1L]]), "?"),
      tags$p("This action is permanent. The data source cannot be recovered after deletion."),
      footer = tagList(
        actionButton("cancel_delete_data_source", "Cancel", class = "btn-secondary"),
        actionButton("confirm_delete_data_source", "Delete permanently", class = "btn-danger")
      )
    ))
  })

  observeEvent(input$cancel_delete_data_source, {
    pending_delete(NULL)
    removeModal()
  })

  observeEvent(input$confirm_delete_data_source, {
    source_id <- req(pending_delete())
    pending_delete(NULL)
    removeModal()

    deleted <- tryCatch({
      delete_element(type = "data_source", id = source_id, user = user)
      TRUE
    }, error = function(error) {
      showNotification("Could not complete deletion. Check database access and file storage.", type = "error")
      FALSE
    })

    data_sources_updated(data_sources_updated() + 1)
    if (deleted) showNotification("Data source permanently deleted.", type = "message")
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
          choices = set_names(names(data_source_visibility), data_source_visibility),
          selected = form$visibility,
          selectize = FALSE,
          width = "240px"
        )
      } else {
        tags$div(
          class = "mb-3",
          tags$div(class = "form-label", "Visibility"),
          data_source_visibility[[form$visibility]]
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
      req(is_string(choice), choice %in% names(data_source_visibility))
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
    data_sources_updated(data_sources_updated() + 1)
    nav_select("studio_nav", selected = "dataSources")
    showNotification("Data source saved.", type = "message")
  }) |>
    bindEvent(input$save_data_source, input$save_data_source_top, ignoreInit = TRUE)
}

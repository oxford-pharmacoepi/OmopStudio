
server <- function(input, output, session) {
  data_sources_updated <- reactiveVal(0)
  current_data_source <- reactiveVal(NULL)
  new_data_source_open <- reactiveVal(FALSE)

  output$data_source_sections <- renderUI({
    data_sources_updated()
    access <- visible_element(user, "data_source")
    visible_ids <- unlist(access, use.names = FALSE)
    data_sources <- db$elements |>
      filter(
        .data$element_type == "data_source",
        .data$element_id %in% .env$visible_ids
      ) |>
      select("element_id", "name") |>
      collect()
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
                list(sources$name, sources$element_id),
                \(name, id) data_source_row(name, id, access_type)
              )
            )
          }
        )
      })
  })

  observeEvent(input$new_data_source, {
    new_data_source_open(TRUE)
    nav_select("studio_nav", selected = "newDataSource")
  })

  output$new_data_source_form <- renderUI({
    req(input$new_data_source)
    data_source_form()
  })

  observeEvent(input$back_to_data_sources, {
    new_data_source_open(FALSE)
    nav_select("studio_nav", selected = "dataSources")
  })

  observeEvent(input$save_new_data_source, {
    req(new_data_source_open(), input$studio_nav == "newDataSource")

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
        id = NULL,
        user = user,
        name = paste0(arguments$dataSourceName, " (", arguments$dataSourceAcronym, ")"),
        visibility = "private"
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

    new_data_source_open(FALSE)
    data_sources_updated(data_sources_updated() + 1)
    nav_select("studio_nav", selected = "dataSources")
    showNotification("Data source saved.", type = "message")
  })

  show_data_source_modal <- function(source_id, source) {
    current_data_source(source_id)

    showModal(modalDialog(
      title = "Edit data source",
      textInput(
        "data_source_name",
        "Name",
        value = source$data_source_name[[1]]
      ),
      textInput(
        "data_source_file",
        "File reference",
        value = if (is.na(source$data_source_file[[1]])) {
          ""
        } else {
          source$data_source_file[[1]]
        }
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("save_data_source", "Save", class = "btn-primary")
      ),
      easyClose = FALSE
    ))
  }

  observeEvent(input$edit_data_source_id, {
    source_id <- as.character(input$edit_data_source_id)
    access <- visible_element(user, "data_source")
    can_edit <- source_id %in% c(
      access$owned,
      access$shared_write,
      access$public_write
    )

    if (!can_edit) {
      showNotification("You do not have permission to edit this data source.", type = "error")
      return()
    }

    source <- db$data_source |>
      filter(.data$data_source_id == .env$source_id) |>
      collect()

    if (nrow(source) != 1) {
      showNotification("The data source could not be found.", type = "error")
      return()
    }

    show_data_source_modal(source_id, source)
  })

  observeEvent(input$save_data_source, {
    source_id <- req(current_data_source())

    source_name <- trimws(input$data_source_name)
    if (!nzchar(source_name)) {
      showNotification("Enter a name for the data source.", type = "error")
      return()
    }

    source_file <- trimws(input$data_source_file)
    if (!nzchar(source_file)) source_file <- NA_character_

    access <- visible_element(user, "data_source")
    can_edit <- source_id %in% c(
      access$owned,
      access$shared_write,
      access$public_write
    )

    if (!can_edit) {
      showNotification("You no longer have permission to edit this data source.", type = "error")
      removeModal()
      return()
    }

    rows_updated <- dbExecute(
      con,
      paste0(
        "UPDATE ", schema, ".data_source ",
        "SET data_source_name = $1, data_source_file = $2, ",
        "updated_at = CURRENT_TIMESTAMP ",
        "WHERE data_source_id = $3 AND (owner_id = $4 OR visibility = 'public_write' ",
        "OR EXISTS (SELECT 1 FROM ", schema, ".permissions ",
        "WHERE element = 'data_source' AND element_id = $3 AND user_id = $4 ",
        "AND permission = 'write'))"
      ),
      params = list(source_name, source_file, source_id, user)
    )

    if (rows_updated != 1) {
      showNotification("The data source was not updated.", type = "error")
      removeModal()
      return()
    }

    removeModal()
    data_sources_updated(data_sources_updated() + 1)
    showNotification("Data source saved.", type = "message")
  })
}

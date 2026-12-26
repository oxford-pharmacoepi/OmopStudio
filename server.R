
server <- function(input, output, session) {
  if (hosted) {
    # Shiny also uses these proxy credentials to bind uploads and downloads to the session user.
    user <- session$user
    if (!is_string(user) || !grepl("^[A-Za-z0-9._:-]{1,255}$", user)) {
      session$close()
      return(invisible(NULL))
    }
    username <- session$request$HTTP_X_OMOPSTUDIO_USERNAME %||% "HDS account"
    email <- session$request$HTTP_X_OMOPSTUDIO_EMAIL
    register_hds_user(user, username)
    output$studio_profile <- renderUI({
      tags$span(
        class = "studio-profile",
        tags$span(class = "studio-avatar", `aria-hidden` = "true", toupper(substr(username, 1L, 1L))),
        tags$span(class = "studio-profile-copy", tags$strong(username), tags$span(email))
      )
    })
  } else {
    user <- development_user
  }

  elements_updated <- reactiveVal(0)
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
          access <- visible_element(user, type)
          if (!element_id %in% unlist(access, use.names = FALSE)) {
            cli_abort("You do not have permission to export this {label}.")
          }
          path <- element_path(type, element_id)
          if (!suppressWarnings(file.copy(path, file))) {
            cli_abort("Could not export the saved {label}.")
          }
        }
      )
    })
  }

  output$data_source_sections <- renderUI({
    elements_updated()
    access <- visible_element(user, "data_source")
    data_sources <- visible_element_rows("data_source", access)
    register_element_downloads(data_sources, "data_source", "data source")
    element_sections(data_sources, access, "data_source")
  })

  output$codelist_sections <- renderUI({
    elements_updated()
    access <- visible_element(user, "codelist")
    element_sections(visible_element_rows("codelist", access), access, "codelist")
  })

  # Cohorts ----
  cohort_types <- cohort_type_choices("cohort")
  inclusion_types <- cohort_type_choices("cohort_inclusion")

  cohort_rows <- reactive({
    elements_updated()
    access <- visible_element(user, "cohort")
    list(access = access, rows = visible_element_rows("cohort", access))
  })

  output$cohort_sections <- renderUI({
    cohorts <- cohort_rows()
    register_element_downloads(cohorts$rows, "cohort", "cohort")
    element_sections(cohorts$rows, cohorts$access, "cohort")
  })

  cohort_choices <- reactive({
    form <- req(current_cohort())
    cohort_rows()$rows |>
      add_count(.data$name) |>
      filter(.data$n == 1L, !.data$element_id %in% .env$form$id) |>
      arrange(.data$name) |>
      pull("name")
  })

  codelist_choices <- reactive({
    elements_updated()
    access <- visible_element(user, "codelist")
    visible_element_rows("codelist", access) |>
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
    req(is_string(id))
    access <- visible_element(user, "cohort")
    allowed_ids <- if (copy) {
      unlist(access, use.names = FALSE)
    } else {
      c(access$owned, access$shared_write, access$public_write)
    }
    if (!id %in% allowed_ids) {
      showNotification("You do not have permission for this action.", type = "error")
      return()
    }

    cohort <- tryCatch(read_cohort(element_path("cohort", id)), error = function(error) {
      showNotification("Could not open the saved cohort.", type = "error")
      NULL
    })
    if (is.null(cohort)) return()

    name <- names(cohort)[[1L]]
    if (copy) {
      open_cohort("Copy cohort", paste(name, "(copy)"), cohort[[1L]])
    } else {
      visibility <- visible_element_rows("cohort", list(id)) |> pull("visibility")
      req(is_string(visibility))
      open_cohort("Edit cohort", name, cohort[[1L]], id, visibility, id %in% access$owned)
    }
  }

  observeEvent(input$edit_cohort_id, {
    open_saved_cohort(input$edit_cohort_id)
  })

  observeEvent(input$copy_cohort_id, {
    open_saved_cohort(input$copy_cohort_id, copy = TRUE)
  })

  output$cohort_form_title <- renderText({
    req(current_cohort())$title
  })

  output$cohort_details <- renderUI({
    form <- req(current_cohort())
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
    form <- req(current_cohort())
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
      newCodelistWithDetails(read_json(element_path("codelist", id), simplifyVector = TRUE)),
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
      read_json(element_path("data_source", source_id), simplifyVector = TRUE)[[1L]],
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
    if (input$studio_nav != "cohortForm") {
      current_cohort(NULL)
      if (!is.null(current_inclusion())) {
        current_inclusion(NULL)
        removeModal()
      }
    }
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

element_share_labels <- c(read = "Can view", write = "Can edit")
element_tabs <- c(data_source = "dataSources", codelist = "codelists", cohort = "cohorts", study = "studies")
element_roles <- c(owned = "owner", shared_write = "write", public_write = "write",
                   shared_read = "read", public_read = "read")

element_access_rows <- function(user, type, id = NA_character_) {
    dbGetQuery(con, paste(
        "SELECT element.element_id, element.name, element.visibility, element.study_revision,",
        "CASE WHEN element.owner_id = $1 THEN 'owned'",
        "WHEN grant_row.permission = 'write' THEN 'shared_write'",
        "WHEN element.visibility = 'public_write' THEN 'public_write'",
        "WHEN grant_row.permission = 'read' THEN 'shared_read'",
        "ELSE element.visibility END AS access",
        "FROM", db_name("elements"), "AS element",
        "LEFT JOIN", db_name("permissions"), "AS grant_row",
        "ON grant_row.element_type = element.element_type AND grant_row.element_id = element.element_id",
        "AND grant_row.user_id = $1",
        "WHERE element.element_type = $2 AND ($3::text IS NULL OR element.element_id = $3)",
        "AND (element.owner_id = $1 OR grant_row.user_id IS NOT NULL",
        "OR element.visibility IN ('public_read', 'public_write'))",
        "ORDER BY element.updated_at DESC, element.element_id"
    ), params = list(user, type, id))
}

require_element_access <- function(type, id, user, allowed, lock = c("SHARE", "UPDATE")) {
    lock <- match.arg(lock)
    if (!is_string(id) || !grepl(paste0("^", prefix(type), "-[0-9]+$"), id)) {
        cli_abort("This item is unavailable.", class = "element_access_denied")
    }

    # Call in a READ COMMITTED transaction. Saves, deletes, and grant changes
    # lock the same element. Check access in a new statement after acquiring it.
    locked <- dbGetQuery(con, paste(
        "SELECT 1 FROM", db_name("elements"),
        "WHERE element_type = $1 AND element_id = $2 FOR", lock
    ), params = list(type, id))
    if (nrow(locked)) {
        row <- element_access_rows(user, type, id)
        row$role <- unname(element_roles[row$access])
        if (nrow(row) == 1L && row$role[[1L]] %in% allowed) return(row)
    }
    cli_abort("This item is unavailable or your access has changed.", class = "element_access_denied")
}

with_element_file <- function(type, id, user, read, allowed = c("owner", "read", "write")) {
    dbWithTransaction(con, {
        dbExecute(con, "SET TRANSACTION ISOLATION LEVEL READ COMMITTED")
        row <- require_element_access(type, id, user, allowed)
        path <- if (type == "study") study_path(id, row$study_revision[[1L]]) else element_path(type, id)
        read(path, row)
    })
}

element_shares <- function(type, id, user) {
    dbGetQuery(con, paste(
        "SELECT recipient.user_id, recipient.user_name, grant_row.permission",
        "FROM", db_name("elements"), "AS element",
        "JOIN", db_name("permissions"), "AS grant_row",
        "ON grant_row.element_type = element.element_type AND grant_row.element_id = element.element_id",
        "JOIN", db_name("users"), "AS recipient ON recipient.user_id = grant_row.user_id",
        "WHERE element.element_type = $1 AND element.element_id = $2 AND element.owner_id = $3",
        "ORDER BY recipient.user_name, recipient.user_id"
    ), params = list(type, id, user))
}

save_element_share <- function(type, id, user, recipient, permission = NULL) {
    if (!is_string(type) || !type %in% names(element_tabs)) cli_abort("Choose a shareable item.")
    if (!is_string(recipient) || !nzchar(recipient) || identical(recipient, user)) {
        cli_abort("Choose another HDS user.")
    }
    if (!is.null(permission) && (!is_string(permission) || !permission %in% names(element_share_labels))) {
        cli_abort("Choose view or edit access.")
    }

    dbWithTransaction(con, {
        dbExecute(con, "SET TRANSACTION ISOLATION LEVEL READ COMMITTED")
        require_element_access(type, id, user, "owner", lock = "UPDATE")
        if (is.null(permission)) {
            dbExecute(con, paste(
                "DELETE FROM", db_name("permissions"),
                "WHERE element_type = $1 AND element_id = $2 AND user_id = $3"
            ), params = list(type, id, recipient))
        } else {
            dbExecute(con, paste(
                "INSERT INTO", db_name("permissions"), "(element_type, element_id, user_id, permission)",
                "VALUES ($1, $2, $3, $4) ON CONFLICT (element_type, element_id, user_id)",
                "DO UPDATE SET permission = EXCLUDED.permission"
            ), params = list(type, id, recipient, permission))
        }
    })
}

element_share_server <- function(input, output, session, user, elements_updated) {
    sharing <- reactiveVal(NULL)
    shares <- reactive({
        elements_updated()
        item <- req(sharing())
        element_shares(item$type, item$id, user)
    })

    iwalk(element_tabs, \(tab, type) {
        event <- paste0("share_", type, "_id")
        observeEvent(input[[event]], {
            id <- input[[event]]
            req(input$studio_nav == tab, is_string(id))
            row <- element_access_rows(user, type, id)
            if (nrow(row) != 1L || row$access[[1L]] != "owned") {
                showNotification("Only the owner can manage access.", type = "error")
                return()
            }
            recipients <- db$users |>
                filter(.data$user_id != .env$user) |>
                select("user_id", "user_name") |>
                arrange(.data$user_name, .data$user_id) |>
                collect()
            labels <- recipients$user_name
            duplicates <- duplicated(labels) | duplicated(labels, fromLast = TRUE)
            labels[duplicates] <- paste0(labels[duplicates], " (", recipients$user_id[duplicates], ")")
            sharing(list(type = type, id = id))
            showModal(modalDialog(
                title = paste("Share", row$name[[1L]]),
                if (type == "study") tags$p("Recipients can see the study and the definitions it contains."),
                if (row$visibility[[1L]] != "private") {
                    tags$p("This item also has public access. Visibility settings still apply after a named grant is revoked.")
                },
                if (nrow(recipients)) tagList(
                    selectizeInput("element_share_user", "HDS user",
                                   c("Choose a user" = "", set_names(recipients$user_id, labels)), width = "100%"),
                    selectInput("element_share_permission", "Access", set_names(names(element_share_labels), element_share_labels),
                                selectize = FALSE, width = "100%"),
                    actionButton("element_share_save", "Save access", class = "btn-primary")
                ) else tags$p("Recipients appear after they sign in to OmopStudio."),
                tags$h3(class = "h5 mt-4", "Named access"),
                uiOutput("element_share_list"),
                footer = actionButton("element_share_close", "Done", class = "btn-secondary")
            ))
        })
    })

    output$element_share_list <- renderUI({
        rows <- shares()
        if (!nrow(rows)) return(tags$p(class = "studio-empty-state", "Nobody has a named grant."))
        tags$ul(class = "studio-source-list", pmap(rows, \(user_id, user_name, permission) {
            tags$li(class = "studio-source-row",
                tags$div(tags$strong(user_name), tags$div(class = "small text-muted", element_share_labels[[permission]])),
                tags$button(
                    type = "button", class = "btn btn-sm btn-outline-danger",
                    `aria-label` = paste("Revoke access for", user_name), `data-user-id` = user_id,
                    onclick = "Shiny.setInputValue('element_share_revoke', this.dataset.userId, {priority: 'event'});",
                    "Revoke"
                )
            )
        }))
    })

    observeEvent(input$element_share_user, {
        req(sharing())
        rows <- shares()
        permission <- rows$permission[rows$user_id == input$element_share_user]
        updateSelectInput(session, "element_share_permission", selected = if (length(permission)) permission[[1L]] else "read")
    })

    change_access <- function(recipient, permission = NULL) {
        item <- req(sharing())
        req(input$studio_nav == element_tabs[[item$type]], is_string(recipient), nzchar(recipient))
        saved <- tryCatch({
            save_element_share(item$type, item$id, user, recipient, permission)
            TRUE
        }, error = function(error) {
            showNotification("Could not change access. Check the item and recipient.", type = "error")
            FALSE
        })
        if (saved) {
            elements_updated(elements_updated() + 1L)
            updateSelectizeInput(session, "element_share_user", selected = "")
            showNotification(if (is.null(permission)) "Access revoked." else "Access saved.", type = "message")
        }
    }
    observeEvent(input$element_share_save, change_access(input$element_share_user, req(input$element_share_permission)))
    observeEvent(input$element_share_revoke, change_access(input$element_share_revoke))
    observeEvent(input$element_share_close, {
        sharing(NULL)
        removeModal()
    })
}

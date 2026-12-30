# Element access, roles and file-access guards.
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

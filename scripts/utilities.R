# Shared visibility labels and element-list presentation helpers.
visibility_options <- c(
  private = "Private",
  public_read = "Public read",
  public_write = "Public write"
)

element_action <- function(label, glyph, available, class, id, type) {
  if (available) {
    tags$button(
      type = "button",
      class = paste("btn btn-sm", class),
      title = label,
      `aria-label` = label,
      `data-source-id` = id,
      onclick = paste0(
        "Shiny.setInputValue('", tolower(label), "_", type,
        "_id', this.dataset.sourceId, {priority: 'event'});"
      ),
      icon(glyph)
    )
  } else {
    tags$span(class = "studio-action-placeholder", `aria-hidden` = "true")
  }
}

element_row <- function(name, id, access, visibility, type) {
  visibility_label <- visibility_options[[visibility]]
  tags$li(
    class = "studio-source-row",
    tags$span(
      class = "studio-source-name",
      tags$span(
        class = paste("studio-source-visibility", paste0("studio-visibility-", visibility)),
        role = "img",
        title = visibility_label,
        `aria-label` = visibility_label,
        icon(switch(visibility, private = "lock", public_read = "eye", public_write = "pen"))
      ),
      tags$span(
        name,
        if (type == "study" && access %in% c("shared_read", "shared_write")) {
          tags$small(class = "d-block text-muted", element_share_labels[[sub("^shared_", "", access)]])
        }
      )
    ),
    tags$div(
      class = "studio-source-actions",
      if (type != "study") {
        element_action("View", "eye", TRUE, "btn-outline-secondary", id, type)
      },
      if (type != "study" || access != "shared_read") {
        element_action("Edit", "pen-to-square", access %in% c("owned", "shared_write", "public_write"), "btn-outline-secondary", id, type)
      },
      if (type != "study" || access == "owned") {
        element_action("Copy", "copy", TRUE, "btn-outline-secondary", id, type)
      },
      if (type != "study") {
        element_action("Delete", "xmark", access == "owned", "btn-outline-danger", id, type)
      },
      if (type == "study") {
        element_action("Review", "clipboard-check", TRUE, "btn-outline-secondary", id, type)
      },
      if (access == "owned") {
        element_action("Share", "user-plus", TRUE, "btn-outline-secondary", id, type)
      },
      if (type %in% c("data_source", "cohort")) {
        downloadLink(
          paste0("export_", type, "_", id),
          label = icon("download"),
          class = "btn btn-sm btn-outline-secondary",
          title = "Export",
          `aria-label` = "Export"
        )
      }
    )
  )
}

element_sections <- function(elements, type) {
  section_names <- c(
    owned = "Owned by me",
    shared_write = "Shared with write access",
    public_write = "Public with write access",
    shared_read = "Shared with read access",
    public_read = "Public with read access"
  )
  element_label <- switch(type, codelist = "codelists", cohort = "cohorts", "data sources")

  imap(section_names, \(title, access_type) {
    rows <- filter(elements, .data$access == .env$access_type)

    tags$details(
      class = "studio-source-group",
      open = if (access_type == "owned" || (nrow(rows) && startsWith(access_type, "shared_"))) "open" else NULL,
      tags$summary(
        tags$span(class = "studio-section-title", title),
        tags$span(class = "studio-section-count", paste0("(", nrow(rows), ")"))
      ),
      if (nrow(rows) == 0) {
        tags$p(class = "studio-empty-state", paste0("No ", element_label, " in this section."))
      } else {
        tags$ul(
          class = "studio-source-list",
          pmap(
            list(rows$name, rows$element_id, rows$visibility),
            \(name, id, visibility) element_row(name, id, access_type, visibility, type)
          )
        )
      }
    )
  })
}

# Cross-cutting cohort format helpers shared by the study views.
cohort_field_label <- function(argument) {
  label <- gsub("_", " ", argument, fixed = TRUE)
  paste0(toupper(substr(label, 1, 1)), substring(label, 2))
}

format_cohort_field <- function(value) {
  paste(ifelse(is.na(value), "NA", as.character(value)), collapse = ", ")
}


server <- function(input, output, session) {
  output$data_source_sections <- renderUI({
    access <- visible_element(user, "data_source")
    data_sources <- collect(db$data_source)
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
          filter(.data$data_source_id %in% source_ids)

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
                list(sources$data_source_name, sources$data_source_id),
                \(name, id) data_source_row(name, id, access_type)
              )
            )
          }
        )
      })
  })
}

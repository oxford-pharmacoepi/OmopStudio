library(bslib)
library(htmltools)
library(shiny)

studio_card <- function(title, description, value, icon) {
  tags$a(
    href = paste0("#", value),
    class = "studio-card",
    `data-nav-target` = value,
    tags$span(class = "studio-card-icon", `aria-hidden` = "true", icon),
    tags$span(
      class = "studio-card-copy",
      tags$strong(title),
      tags$span(description)
    ),
    tags$span(class = "studio-card-arrow", `aria-hidden` = "true", "→")
  )
}

page_navbar(
  title = tags$span(
    class = "studio-brand",
    tags$img(src = "hds_logo.svg", alt = "Health Data Sciences"),
    tags$strong("OmopStudio")
  ),
  id = "studio_nav",
  fillable = FALSE,
  window_title = "OmopStudio | Health Data Sciences",
  header = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "studio.css"),
    tags$link(rel = "stylesheet", href = "study-review.css"),
    if (hosted) tagList(
      tags$link(rel = "stylesheet", href = "/assets/hds-profile.css"),
      tags$script(src = "/assets/hds-profile.js", defer = NA)
    ),
    tags$script(HTML("\n      document.addEventListener('click', function (event) {\n        const card = event.target.closest('[data-nav-target]');\n        if (!card) return;\n        event.preventDefault();\n        const value = card.getAttribute('data-nav-target');\n        const tab = document.querySelector('#studio_nav [data-value=\\\"' + value + '\\\"]');\n        if (tab) tab.click();\n      });\n    "))
  ),
  # nav bar ----
  nav_panel(
    "Home",
    value = "home",
    tags$main(
      class = "studio-home",
      tags$section(
        class = "studio-welcome",
        tags$p(class = "studio-eyebrow", "YOUR RESEARCH WORKSPACE"),
        tags$h1("Welcome to OmopStudio"),
        tags$p("Create and manage your data sources, codelists, cohorts and studies in one place.")
      ),
      tags$section(
        class = "studio-grid",
        `aria-label` = "OmopStudio sections",
        studio_card("Data sources", "Connect and manage your data sources.", "dataSources", icon("database")),
        studio_card("Codelists", "Create and organise reusable codelists.", "codelists", icon("list-check")),
        studio_card("Cohorts", "Define and manage research cohorts.", "cohorts", icon("users")),
        studio_card("Studies", "Bring your research work together.", "studies", icon("clipboard-list"))
      )
    )
  ),
  # data sources ----
  nav_panel(
    title = "Data sources",
    value = "dataSources",
    tags$main(
      class = "studio-section",
      tags$div(
        class = "studio-source-heading",
        tags$h1("Data sources"),
        tags$div(
          class = "d-flex flex-wrap gap-2",
          actionButton("import_data_source", "Import", icon = icon("upload"), class = "btn-outline-secondary"),
          actionButton(
            "new_data_source",
            tagList(tags$span(`aria-hidden` = "true", "+"), " New data source"),
            class = "btn-primary"
          )
        )
      ),
      uiOutput("data_source_sections")
    )
  ),
  nav_panel_hidden(
    value = "dataSourceForm",
    tags$main(
      class = "studio-section",
      tags$div(
        class = "studio-source-heading",
        tags$h1(textOutput("data_source_form_title", inline = TRUE)),
        tags$div(
          class = "d-flex flex-wrap gap-2",
          actionButton(
            "back_to_data_sources",
            "Back to data sources",
            class = "btn-outline-secondary"
          ),
          actionButton("save_data_source_top", "Save", class = "btn-primary")
        )
      ),
      uiOutput("data_source_form"),
      tags$div(
        class = "d-flex justify-content-end",
        actionButton("save_data_source", "Save", class = "btn-primary")
      )
    )
  ),
  # codelists ----
  nav_panel(
    title = "Codelists",
    value = "codelists",
    tags$main(
      class = "studio-section",
      tags$div(
        class = "studio-source-heading",
        tags$h1("Codelists"),
        actionButton("import_codelist", "Import codelist", icon = icon("upload"), class = "btn-primary")
      ),
      uiOutput("codelist_sections")
    )
  ),
  # cohorts ----
  nav_panel(
    title = "Cohorts",
    value = "cohorts",
    tags$main(
      class = "studio-section",
      tags$div(
        class = "studio-source-heading",
        tags$h1("Cohorts"),
        tags$div(
          class = "d-flex flex-wrap gap-2",
          actionButton("import_cohort", "Import", icon = icon("upload"), class = "btn-outline-secondary"),
          actionButton("new_cohort", "New cohort", icon = icon("plus"), class = "btn-primary")
        )
      ),
      uiOutput("cohort_sections")
    )
  ),
  nav_panel_hidden(
    value = "cohortForm",
    tags$main(
      class = "studio-section",
      tags$div(
        class = "studio-source-heading",
        tags$h1(textOutput("cohort_form_title", inline = TRUE)),
        tags$div(
          class = "d-flex flex-wrap gap-2",
          actionButton("back_to_cohorts", "Back to cohorts", class = "btn-outline-secondary"),
          actionButton("save_cohort_top", "Save", class = "btn-primary")
        )
      ),
      tags$section(
        class = "studio-source-form-section",
        tags$h2("Base cohort"),
        uiOutput("cohort_details", class = "studio-source-form-fields"),
        uiOutput("cohort_base_fields", class = "studio-source-form-fields mt-3")
      ),
      tags$section(
        class = "studio-source-form-section",
        tags$div(
          class = "d-flex flex-wrap align-items-center justify-content-between gap-2 mb-3",
          tags$h2(class = "mb-0", "Inclusion criteria"),
          actionButton("add_cohort_inclusion", "Add criterion", icon = icon("plus"), class = "btn-outline-secondary")
        ),
        uiOutput("cohort_inclusions")
      ),
      tags$div(
        class = "d-flex justify-content-end",
        actionButton("save_cohort", "Save", class = "btn-primary")
      )
    )
  ),
  nav_panel_hidden(
    value = "libraryView",
    tags$main(
      class = "studio-section",
      tags$div(
        class = "studio-source-heading",
        tags$h1(textOutput("library_view_title", inline = TRUE)),
        actionButton("back_from_library_view", "Back to library", class = "btn-outline-secondary")
      ),
      uiOutput("library_view_body")
    )
  ),
  # studies ----
  nav_panel(
    title = "Studies",
    value = "studies",
    tags$main(
      class = "studio-section",
      tags$div(
        class = "studio-source-heading",
        tags$h1("Studies"),
        tags$div(
          class = "d-flex flex-wrap gap-2",
          actionButton("import_study", "Import", icon = icon("upload"), class = "btn-outline-secondary"),
          actionButton("new_study", "New study", icon = icon("plus"), class = "btn-primary")
        )
      ),
      uiOutput("study_list")
    )
  ),
  nav_panel_hidden(
    value = "studyForm",
    tags$main(
      class = "studio-section",
      tags$div(
        class = "studio-source-heading",
        tags$h1(textOutput("study_form_title", inline = TRUE)),
        tags$div(
          class = "d-flex flex-wrap gap-2",
          actionButton("back_to_studies", "Back to studies", class = "btn-outline-secondary"),
          actionButton("review_study", "Review", class = "btn-outline-primary"),
          actionButton("save_study", "Save draft", class = "btn-primary")
        )
      ),
      tags$section(
        class = "studio-source-form-section",
        tags$h2("Study details"),
        uiOutput("study_fields", class = "studio-source-form-fields")
      ),
      uiOutput("study_contents")
    )
  ),
  nav_panel_hidden(
    value = "studyReview",
    tags$main(
      class = "studio-section",
      tags$div(
        class = "studio-source-heading flex-wrap",
        tags$h1("Review study"),
        tags$div(
          class = "d-flex flex-wrap gap-2 align-items-center",
          uiOutput("study_review_navigation"),
          uiOutput("study_review_exports", class = "d-flex flex-wrap gap-2")
        )
      ),
      uiOutput("study_review_checks"),
      uiOutput("study_review_preview")
    )
  ),
  nav_spacer(),
  if (hosted) {
    nav_item(tags$div(
      class = "hds-profile", `data-hds-profile` = NA,
      tags$a(
        class = "hds-profile-account", href = "/account/", `aria-label` = "Manage account",
        title = "Manage account",
        tags$span(class = "hds-profile-avatar", `aria-hidden` = "true", "U"),
        tags$strong(class = "hds-profile-name", "Account")
      ),
      tags$a(class = "hds-profile-signout", href = "/oauth2/sign_out?rd=%2Fsigned-out.html", "Sign out")
    ))
  },
  footer = tags$footer("Health Data Sciences · University of Oxford")
)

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

data_source_row <- function(name, id) {
  tags$li(
    class = "studio-source-row",
    tags$span(
      class = "studio-source-name",
      name,
      tags$span(class = "studio-source-id", paste0(" (", id, ")"))
    ),
    tags$div(
      class = "studio-source-actions",
      tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", "Edit"),
      tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", "Copy"),
      tags$button(type = "button", class = "btn btn-sm btn-outline-danger", "Delete"),
      tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", "Export"),
      tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", "Share")
    )
  )
}

page_navbar(
  title = tags$span(
    class = "studio-brand",
    tags$img(src = "hds_logo.svg", alt = "Health Data Sciences"),
    tags$strong("OmopStudio")
  ),
  id = "studio_nav",
  window_title = "OmopStudio | Health Data Sciences",
  header = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "studio.css"),
    tags$script(HTML("\n      document.addEventListener('click', function (event) {\n        const card = event.target.closest('[data-nav-target]');\n        if (!card) return;\n        event.preventDefault();\n        const value = card.getAttribute('data-nav-target');\n        const tab = document.querySelector('#studio_nav [data-value=\\\"' + value + '\\\"]');\n        if (tab) tab.click();\n      });\n      window.addEventListener('load', function () {\n        fetch('/api/profile', { cache: 'no-store' })\n          .then(function (response) {\n            if (!response.ok) return null;\n            return {\n              username: response.headers.get('X-Auth-Request-Preferred-Username') ||\n                response.headers.get('X-Auth-Request-User'),\n              email: response.headers.get('X-Auth-Request-Email')\n            };\n          })\n          .then(function (profile) {\n            if (!profile) return;\n            const name = (profile.username || profile.email || '').trim();\n            if (name) document.getElementById('studio-user').textContent = name;\n          })\n          .catch(function () {});\n      });\n    "))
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
        studio_card("Data sources", "Connect and manage your data sources.", "dataSources", "01"),
        studio_card("Codelists", "Create and organise reusable codelists.", "codelists", "02"),
        studio_card("Cohorts", "Define and manage research cohorts.", "cohorts", "03"),
        studio_card("Studies", "Bring your research work together.", "studies", "04")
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
        tags$div(
          tags$h1("Data sources"),
          tags$p("Your data sources and their connection details.")
        ),
        tags$button(
          type = "button",
          class = "btn btn-primary",
          tags$span(`aria-hidden` = "true", "+"),
          " New data source"
        )
      ),
      tags$p(class = "studio-preview-note", "Illustrative entries for the interface draft."),
      tags$ul(
        class = "studio-source-list",
        data_source_row("Example data source", "EX-01"),
        data_source_row("Another data source", "EX-02")
      )
    )
  ),
  # codelists ----
  nav_panel(
    title = "Codelists",
    value = "codelists",
    tags$main(
      class = "studio-section",
      tags$h1("Codelists"),
      tags$p("Codelist management will be developed here.")
    )
  ),
  # cohorts ----
  nav_panel(
    title = "Cohorts",
    value = "cohorts",
    tags$main(
      class = "studio-section",
      tags$h1("Cohorts"),
      tags$p("Cohort management will be developed here.")
    )
  ),
  # studies ----
  nav_panel(
    title = "Studies",
    value = "studies",
    tags$main(
      class = "studio-section",
      tags$h1("Studies"),
      tags$p("Study management will be developed here.")
    )
  ),
  nav_spacer(),
  # sign in ----
  nav_item(tags$span(id = "studio-user", class = "studio-user", "Signed-in account")),
  # sign out ----
  nav_item(tags$a(class = "studio-signout", href = "/oauth2/sign_out?rd=%2Fsigned-out.html", "Sign out")),
  footer = tags$footer("Health Data Sciences · University of Oxford")
)

study_review_problems <- function(sap) {
    problems <- OmopSap::checkSap(sap, validation = "silent")$message
    targets <- map_chr(sap$cohorts, \(cohort) cohort$base_cohort$target_cohort %||% "")
    seen <- character()
    for (name in names(targets)) {
        path <- character()
        target <- name
        while (target %in% names(targets) && !target %in% seen && !target %in% path) {
            path <- c(path, target)
            target <- targets[[target]]
        }
        if (target %in% path) {
            cycle <- path[seq.int(match(target, path), length(path))]
            problems <- c(problems, paste0("Circular target cohort reference (", paste(c(cycle, target), collapse = " → "), ")."))
        }
        seen <- c(seen, path)
    }

    if (!length(sap$data_sources)) {
        steps <- which(map_lgl(sap$data_source_modifications, \(item) !length(item$data_source_name)))
        analyses <- names(keep(sap$analyses, \(item) !length(item$data_source_name)))
        if (length(steps) || length(analyses)) {
            problems <- c(problems, "Add a data source to the study for modifications or analyses that use all study data sources.")
        }
    }
    problems
}

study_review_label <- function(field) {
    labels <- c(study_id = "Study ID", data_source_acronym = "Data source acronym",
                concept_id = "Concept ID", type_concept_id = "Type concept IDs",
                sap_schema_version = "SAP schema version", omop_mapping = "OMOP mapping",
                omop_standardisation = "OMOP standardisation",
                omop_quality_control = "OMOP quality control", hma_ema_catalogue = "HMA-EMA catalogue")
    if (field %in% names(labels)) labels[[field]] else cohort_field_label(field)
}

study_review_value <- function(value, field) {
    if (!length(value)) {
        if (field == "data_source_name") return("All study data sources")
        return("Not set")
    }
    if (is.list(value)) {
        return(tags$ul(class = "study-review-values", map(value, \(item) tags$li(study_review_value(item, field)))))
    }
    if (is.logical(value)) value <- ifelse(is.na(value), "Not set", ifelse(value, "Yes", "No"))
    values <- as.character(value)
    values[is.na(values) | values == ""] <- if (inherits(value, "Date") && length(value) == 2L) "Open bound" else "Not set"
    tags$span(class = "study-review-value", paste(values, collapse = ", "))
}

study_review_fields <- function(fields) {
    tags$dl(class = "study-review-fields", imap(fields, \(value, field) {
        tags$div(
            tags$dt(study_review_label(field)),
            tags$dd(study_review_value(value, field))
        )
    }))
}

study_review_codelist <- function(item, expanded) {
    content <- item$content
    size <- nrow(content)
    columns <- intersect(c("concept_id", "concept_name", "descendants", "mapped", "excluded"), names(content))
    extra <- setdiff(names(content), columns)
    tags$details(
        class = "study-review-codelist", open = if (expanded || size <= 25L) NA,
        tags$summary(paste(cohort_field_label(item$type), "·", size, ngettext(size, "concept", "concepts"))),
        if (size) tags$div(class = "study-review-table-wrap", tags$table(
            tags$thead(tags$tr(map(columns, \(field) tags$th(scope = "col", study_review_label(field))),
                               if (length(extra)) tags$th(scope = "col", "Concept details"))),
            tags$tbody(map(seq_len(size), \(index) {
                tags$tr(map(columns, \(field) tags$td(study_review_value(content[[field]][index], field))),
                        if (length(extra)) tags$td(study_review_fields(as.list(content[index, extra, drop = FALSE]))))
            }))
        ))
    )
}

review_data_source <- function(source) {
    imap(source, \(fields, label) tagList(tags$h5(study_review_label(label)), study_review_fields(fields)))
}

review_cohort <- function(cohort) {
    tagList(tags$h5("Base cohort"), study_review_fields(cohort$base_cohort),
            if (length(cohort$inclusions)) tagList(
                tags$h5("Inclusion criteria"),
                tags$ol(class = "study-review-criteria", map(cohort$inclusions, \(criterion) {
                    tags$li(study_review_fields(criterion))
                }))
            ))
}

study_review_document <- function(sap, expanded = FALSE) {
    section <- function(title, items) {
        tags$section(class = "study-review-section", tags$h3(title),
                     if (length(items)) items else tags$p(class = "study-review-empty", "None in this study."))
    }
    item <- function(title, contents) tags$div(class = "study-review-item", tags$h4(title), contents)
    tags$article(
        class = "study-review",
        tags$h2(study_name(sap)),
        section("Study details", list(study_review_fields(c(
            unclass(sap$study)[c("study_id", "authors", "version", "description")],
            list(sap_schema_version = sap$sap_schema_version, generated_at = sap$generated_at)
        )))),
        section("Data sources", imap(sap$data_sources, \(source, name) {
            item(study_component_name("data_sources", name, source), review_data_source(source))
        })),
        section("Data source modifications", imap(sap$data_source_modifications, \(modification, index) {
            item(study_component_name("data_source_modifications", index, modification), study_review_fields(modification))
        })),
        section("Codelists", imap(sap$codelists, \(codes, name) item(name, study_review_codelist(codes, expanded)))),
        section("Cohorts", imap(sap$cohorts, \(cohort, name) {
            item(name, review_cohort(cohort))
        })),
        section("Analyses", imap(sap$analyses, \(analysis, name) item(name, study_review_fields(analysis))))
    )
}

study_pdf_browser <- function() {
    mac_chrome <- "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
    candidates <- c(mac_chrome, unname(Sys.which(c("google-chrome", "chromium", "chromium-browser"))))
    candidates <- candidates[nzchar(candidates) & file.access(candidates, 1L) == 0L]
    if (length(candidates)) candidates[[1L]] else NULL
}

export_study_review <- function(sap, file, type) {
    if (length(study_review_problems(sap))) cli_abort("Resolve the reference issues before exporting this study.")
    directory <- tempfile("study-review-")
    if (!dir.create(directory, mode = "0700")) cli_abort("Could not prepare the study export.")
    on.exit(unlink(directory, recursive = TRUE))

    if (type == "json") {
        rendered <- OmopSap::exportSap(sap, path = directory, validation = "error")
    } else {
        browser <- study_pdf_browser()
        if (is.null(browser)) cli_abort("PDF export requires Chrome or Chromium on the app host.")
        html <- file.path(directory, "review.html")
        rendered <- file.path(directory, "review.pdf")
        stylesheet <- paste(readLines("www/study-review.css", encoding = "UTF-8"), collapse = "\n")
        page <- tagList(
            tags$head(tags$title(study_name(sap)), tags$style(HTML(stylesheet))),
            tags$body(class = "study-review-print", study_review_document(sap, expanded = TRUE))
        )
        htmltools::save_html(page, html)
        args <- c(
            "--headless", "--disable-gpu", "--no-first-run", "--disable-background-networking",
            "--disable-extensions", "--disable-component-update", "--disable-sync", "--no-pdf-header-footer",
            paste0("--user-data-dir=", file.path(directory, "chrome")),
            paste0("--print-to-pdf=", rendered), paste0("file://", utils::URLencode(html))
        )
        log <- file.path(directory, "chrome.log")
        status <- suppressWarnings(system2(browser, shQuote(args), stdout = log, stderr = log, timeout = 45L))
        if (status != 0L || !file.exists(rendered) || file.size(rendered) == 0L) {
            cli_abort("Could not render the study PDF.")
        }
    }

    if (!file.copy(rendered, file, overwrite = TRUE)) cli_abort("Could not download the study export.")
}

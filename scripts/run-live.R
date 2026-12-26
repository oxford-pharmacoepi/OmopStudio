library(cli)

args <- commandArgs(trailingOnly = TRUE)
socket_path <- args[[1L]]
Sys.umask("0077")

if (!readRenviron(args[[2L]])) {
    cli_abort("Could not read the PostgreSQL environment file.")
}
Sys.setenv(
    OMOPSTUDIO_HOSTED = "true",
    OMOPSTUDIO_SCHEMA = "omop_studio_live",
    OMOPSTUDIO_STORAGE_DIR = args[[3L]]
)

if ("--initialize" %in% args) {
    source("scripts/createDatabase.R")
    DBI::dbDisconnect(con)
} else {
    if (unlink(socket_path) != 0L) {
        cli_abort("Could not clear the previous OmopStudio socket.")
    }
    socket <- structure(socket_path, mask = strtoi("0077", base = 8L))
    options(shiny.sanitize.errors = TRUE)
    shiny::runApp(port = socket, launch.browser = FALSE, display.mode = "normal")
}

# Create the empty OmopStudio application tables from data-dict.yaml.
#
# Configure PGUSER and PGPASSWORD in the local R environment before running.
# The id_counters rows are allocator metadata, not application or research data.

library(DBI)
library(RPostgres)
library(yaml)
library(cli)
library(purrr)

dictionary <- read_yaml("data-dict.yaml")

db_name <- "omop_studio"
db_host <- "127.0.0.1"
db_port <- 5432L
db_user <- Sys.getenv("PGUSER")
db_password <- Sys.getenv("PGPASSWORD")
schema_name <- "omop_studio"

con <- dbConnect(
  Postgres(),
  dbname = db_name,
  host = db_host,
  port = db_port,
  user = db_user,
  password = db_password
)

quote_name <- function(name) {
  as.character(dbQuoteIdentifier(con, name))
}

qualified_name <- function(name) {
  paste(quote_name(schema_name), quote_name(name), sep = ".")
}

column_type <- function(type) {
  if (identical(type, "string")) return("TEXT")
  if (identical(type, "datetime")) return("TIMESTAMPTZ")
  if (identical(type, "date")) return("DATE")
  if (identical(type, "boolean")) return("BOOLEAN")
  if (type %in% c("number(id)", "number(ordinal)")) return("BIGINT")
  if (type %in% c("number", "number(quantity)")) return("DOUBLE PRECISION")
  if (identical(type, "enum")) return("TEXT")

  cli_abort("Unsupported data-dict type: {.val {type}}")
}

column_definition <- function(column) {
  constraints <- unlist(column$constraints, use.names = FALSE)
  definition <- paste(quote_name(column$name), column_type(column$type))

  if (any(c("required", "primary_key") %in% constraints)) {
    definition <- paste(definition, "NOT NULL")
  }

  if (identical(column$type, "enum")) {
    enum_values <- dbQuoteString(con, unlist(column$values, use.names = FALSE))
    enum_values <- paste(enum_values, collapse = ", ")
    definition <- paste0(
      definition,
      " CHECK (", quote_name(column$name), " IN (", enum_values, "))"
    )
  }

  definition
}

primary_key_definition <- function(columns) {
  primary_keys <- columns |>
    map_chr(\(column) {
      constraints <- unlist(column$constraints, use.names = FALSE)
      if ("primary_key" %in% constraints) column$name else NA_character_
    }) |>
    discard(is.na)

  if (length(primary_keys) == 0) return(character())

  primary_keys <- map_chr(primary_keys, quote_name)
  paste0("PRIMARY KEY (", paste(primary_keys, collapse = ", "), ")")
}

foreign_key_definition <- function(table_name, column) {
  constraints <- unlist(column$constraints, use.names = FALSE)
  if (!"foreign_key" %in% constraints) return(character())

  relationship <- dictionary$relationships |>
    keep(\(relationship) {
      join_parts <- strsplit(relationship$join, " = ", fixed = TRUE)[[1]]
      any(map_lgl(join_parts, \(part) {
        table_column <- strsplit(trimws(part), ".", fixed = TRUE)[[1]]
        identical(table_column, c(table_name, column$name))
      }))
    })

  if (length(relationship) != 1) {
    cli_abort(
      "Expected one relationship for foreign key {.val {table_name}.{column$name}}."
    )
  }

  join_parts <- strsplit(relationship[[1]]$join, " = ", fixed = TRUE)[[1]]
  target <- keep(join_parts, \(part) {
    table_column <- strsplit(trimws(part), ".", fixed = TRUE)[[1]]
    !identical(table_column, c(table_name, column$name))
  })[[1]]
  target <- strsplit(trimws(target), ".", fixed = TRUE)[[1]]

  paste0(
    "FOREIGN KEY (", quote_name(column$name), ") REFERENCES ",
    qualified_name(target[[1]]), " (", quote_name(target[[2]]), ")"
  )
}

dbExecute(con, paste("CREATE SCHEMA IF NOT EXISTS", quote_name(schema_name)))

walk(dictionary$tables, \(table) {
  definitions <- c(
    map_chr(table$columns, column_definition),
    primary_key_definition(table$columns),
    map(table$columns, \(column) {
      foreign_key_definition(table$name, column)
    }) |>
      flatten_chr()
  ) |>
    discard(is.na)

  create_table_sql <- paste0(
    "CREATE TABLE IF NOT EXISTS ", qualified_name(table$name), " (\n  ",
    paste(definitions, collapse = ",\n  "), "\n)"
  )

  dbExecute(con, create_table_sql)
  cli_alert_info("Ensured table {.val {schema_name}.{table$name}}")
})

# Preserve existing values when rerunning after IDs have been allocated.
counter_table <- qualified_name("id_counters")
dbExecute(
  con,
  paste0(
    "INSERT INTO ", counter_table, " (element_type, next_value) VALUES ",
    "('data_source', 1), ('codelist', 1), ('cohort', 1), ('analysis', 1) ",
    "ON CONFLICT (element_type) DO NOTHING"
  )
)

cli_alert_success("Database tables are ready in schema {.val {schema_name}}.")

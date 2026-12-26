# Create the empty OmopStudio application tables from data-dict.yaml.
#
# Configure PGUSER and PGPASSWORD in the local R environment before running.
# The counter rows are allocator metadata, not application or research data.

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
schema_name <- Sys.getenv("OMOPSTUDIO_SCHEMA", "omop_studio")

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

parse_join_side <- function(side) {
  table_column <- strsplit(trimws(side), ".", fixed = TRUE)[[1]]
  if (length(table_column) != 2) {
    cli_abort("Relationship sides must use table.column names: {.val {side}}")
  }
  table_column
}

parse_relationship_join <- function(join) {
  sides <- strsplit(join, " = ", fixed = TRUE)[[1]]
  if (length(sides) != 2) {
    cli_abort("Relationship joins must use table.column = table.column: {.val {join}}")
  }
  list(from = parse_join_side(sides[[1]]), to = parse_join_side(sides[[2]]))
}

foreign_key_definitions <- function(table_name, columns) {
  dictionary$relationships |>
    map(function(relationship) {
      joins <- unlist(relationship$join, use.names = FALSE)
      if (length(joins) == 0) return(character())

      pairs <- map(joins, parse_relationship_join)
      from_tables <- map_chr(pairs, \(pair) pair$from[[1]])
      to_tables <- map_chr(pairs, \(pair) pair$to[[1]])
      if (!all(from_tables == from_tables[[1]]) || !all(to_tables == to_tables[[1]])) {
        cli_abort("A composite relationship must use one source and one target table.")
      }
      if (table_name != from_tables[[1]]) return(character())

      from_columns <- map_chr(pairs, \(pair) pair$from[[2]])
      to_columns <- map_chr(pairs, \(pair) pair$to[[2]])
      for (column_name in from_columns) {
        column <- keep(columns, \(column) identical(column$name, column_name))
        if (length(column) != 1) {
          cli_abort("Unknown relationship column {.val {table_name}.{column_name}}.")
        }
        constraints <- unlist(column[[1]]$constraints, use.names = FALSE)
        if (!"foreign_key" %in% constraints) {
          cli_abort("Relationship column {.val {table_name}.{column_name}} is not marked foreign_key.")
        }
      }

      paste0(
        "FOREIGN KEY (", paste(map_chr(from_columns, quote_name), collapse = ", "), ") REFERENCES ",
        qualified_name(to_tables[[1]]), " (",
        paste(map_chr(to_columns, quote_name), collapse = ", "), ")"
      )
    }) |>
    flatten_chr()
}

dbExecute(con, paste("CREATE SCHEMA IF NOT EXISTS", quote_name(schema_name)))

walk(dictionary$tables, \(table) {
  definitions <- c(
    map_chr(table$columns, column_definition),
    primary_key_definition(table$columns),
    foreign_key_definitions(table$name, table$columns)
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
counter_table <- qualified_name("counter")
dbExecute(
  con,
  paste0(
    "INSERT INTO ", counter_table, " (element_type, next_value) VALUES ",
    "('data_source', 1), ('codelist', 1), ('cohort', 1), ('analysis', 1) ",
    "ON CONFLICT (element_type) DO NOTHING"
  )
)

cli_alert_success("Database tables are ready in schema {.val {schema_name}}.")

library(bslib)
library(shiny)
library(OmopSap)
library(DBI)
library(RPostgres)
library(here)
library(purrr)
library(dplyr)
library(rlang)
library(jsonlite)

db_name <- "omop_studio"
db_host <- "127.0.0.1"
db_port <- 5432L
db_user <- Sys.getenv("PGUSER")
db_password <- Sys.getenv("PGPASSWORD")

con <- dbConnect(
  Postgres(),
  dbname = db_name,
  host = db_host,
  port = db_port,
  user = db_user,
  password = db_password
)
schema <- "omop_studio"

source(here("scripts", "functions.R"))

db <- read_tables()

user <- "orms0995"

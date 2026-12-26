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
library(cli)
library(OmopSap)
library(CDMConnector)
library(omopgenerics)
library(CodelistGenerator)

source(here("scripts", "functions.R"))

con <- connection()
schema <- "omop_studio"
db <- read_tables()

cdm_schema <- "vocabulary_delphi"
cdm <- cdmFromCon(con = con, cdmSchema = cdm_schema)

user <- "orms0995"

library(bslib)
library(shiny)
library(OmopSap)
library(DBI)
library(RPostgres)

con <- dbConnect(
  drv = Postgres(),
  user
)

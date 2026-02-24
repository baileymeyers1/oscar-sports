#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(purrr)
  library(httr2)
  library(tibble)
})

script_path <- NULL
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("--file=", args, value = TRUE)
if (length(file_arg) > 0) {
  script_path <- normalizePath(sub("--file=", "", file_arg[1]))
}

project_root <- if (!is.null(script_path)) {
  normalizePath(file.path(dirname(script_path), ".."))
} else {
  getwd()
}

setwd(project_root)

source("R/ingest_api.R")

api_key <- Sys.getenv("ODDS_API_KEY")
if (api_key == "") {
  stop("Missing ODDS_API_KEY env var", call. = FALSE)
}

raw_dir <- file.path("data", "raw")
processed_path <- file.path("data", "processed", "combined.csv")

dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

dir.create(dirname(processed_path), recursive = TRUE, showWarnings = FALSE)

sync_api_data(
  api_key = api_key,
  raw_dir = raw_dir,
  processed_path = processed_path,
  sport_key = "americanfootball_ncaaf",
  markets = "h2h"
)

message("Sync complete: ", processed_path)

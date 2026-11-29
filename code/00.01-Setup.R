# =============================================================================
# 00.01-Setup.R
# -----------------------------------------------------------------------------
# Every other script starts with  source("code/00.01-Setup.R").
# This file does three things:
#   1. loads the packages we use everywhere,
#   2. reads the folder locations from your .Renviron file,
#   3. defines a small helper that opens a connection to WRDS.
# Keeping this in one place means that if a path or a package changes, you only
# edit it here instead of in ten scripts.
# =============================================================================

# ---- 1. Packages -------------------------------------------------------------
# DBI + RPostgres : talk to the WRDS PostgreSQL server with SQL.
# dplyr / tidyr   : data manipulation ("verbs" like filter, mutate, join).
# lubridate       : painless date handling (year(), month(), floor_date()).
# arrow           : read/write .parquet files. Parquet is a compressed,
#                   column-based file format: much smaller and faster than .csv,
#                   and it keeps column types (dates stay dates).
# slider          : rolling-window calculations (used for past 12-month returns).
# fixest          : fast regressions with fixed effects and clustered SEs.
# modelsummary    : turns regression objects into publication-style tables.
# flextable       : formats a table (fonts, header rows, alignment) for Word.
# officer         : builds the Word (.docx) file the tables are written into.
library(DBI)
library(RPostgres)
library(dplyr)
library(tidyr)
library(lubridate)
library(arrow)
library(slider)
library(fixest)
library(modelsummary)
library(flextable)
library(officer)

# ---- 2. Folder locations -----------------------------------------------------
# R reads .Renviron (in the project folder) when the project opens, so these
# values are available through Sys.getenv(). If you edit .Renviron, restart R
# (Session > Restart R) so the new values are picked up.
data_path  <- Sys.getenv("DATA_PATH")
table_path <- Sys.getenv("TABLE_PATH")

if (!nzchar(data_path))  stop("DATA_PATH is not set. Check .Renviron and restart R.")
if (!nzchar(table_path)) stop("TABLE_PATH is not set. Check .Renviron and restart R.")

# Every file a script saves starts with that script's number, e.g.
#   01.01_crsp_msf.parquet       came from 01.01-Download-CRSP-Monthly.R
#   02.03_insider_trades_classified.parquet  came from 02.03-Classify-...R
# So when you open the Data folder you can tell at a glance which script made
# each file, and which script to re-run if something looks wrong.
# out_file("01.01", "crsp_msf") builds that full path for us.
out_file <- function(script, name, ext = "parquet") {
  file.path(data_path, paste0(script, "_", name, ".", ext))
}
table_file <- function(script, name, ext) {
  file.path(table_path, paste0(script, "_", name, ".", ext))
}
dir.create(data_path,  showWarnings = FALSE, recursive = TRUE)
dir.create(table_path, showWarnings = FALSE, recursive = TRUE)

# ---- Word table style ----------------------------------------------------------
# Both table scripts write a .docx with the same look: Times New Roman 11,
# numbers centered, autofit width. Defining it once keeps the tables matching.
style_word_table <- function(ft, num_cols) {
  ft |>
    flextable::font(fontname = "Times New Roman", part = "all") |>
    flextable::fontsize(size = 11, part = "all") |>
    flextable::align(j = num_cols, align = "center", part = "all") |>
    flextable::set_table_properties(layout = "autofit")
}

# ---- 3. Sample dates ---------------------------------------------------------
# The paper's insider data run January 1986 - December 2007. The tables start
# in 1989 because an insider needs three prior years (1986-88) of trades
# before we can call them routine or opportunistic.
insider_start <- as.Date("1986-01-01")
insider_end   <- as.Date("2007-12-31")
table_start_year <- 1989
table_end_year   <- 2007

# CRSP has to start a bit earlier (past 12-month returns for early 1986) and
# end a bit later (next-month returns for trades made in December 2007).
crsp_start <- as.Date("1984-01-01")
crsp_end   <- as.Date("2008-12-31")

# ---- 4. A month counter ------------------------------------------------------
# Dates like 1997-04-30 are awkward for "the month before" logic. We turn every
# date into a single integer that goes up by one each month
# (Jan 1997 = 1997*12 + 0, Feb 1997 = 1997*12 + 1, ...). Then "next month" is
# simply mi + 1 and "12 months ago" is mi - 12, with no calendar headaches.
month_index <- function(date) year(date) * 12L + month(date) - 1L

# ---- 5. WRDS connection helper -----------------------------------------------
# WRDS runs a PostgreSQL database. Your username and password are stored in
# the Windows credential store through the keyring package (the same
# "RStudio Keyring Secrets" entries as your previous project), so they never
# appear in a script or in git. keyring::key_get() reads them back.
# (WRDS may also send a Duo push to your phone.)
#
# If you ever need to re-save them, run once in the console:
#   keyring::key_set("RStudio Keyring Secrets", "WRDS user")
#   keyring::key_set("RStudio Keyring Secrets", "WRDS pw")
connect_wrds <- function() {
  user <- keyring::key_get("RStudio Keyring Secrets", "WRDS user")
  pw   <- keyring::key_get("RStudio Keyring Secrets", "WRDS pw")
  dbConnect(
    Postgres(),
    host     = "wrds-pgdata.wharton.upenn.edu",
    port     = 9737,
    dbname   = "wrds",
    sslmode  = "require",
    user     = user,
    password = pw
  )
}

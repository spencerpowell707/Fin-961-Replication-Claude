# =============================================================================
# 01.04-Download-Insider-Trades.R
# -----------------------------------------------------------------------------
# Insider trades come from the Thomson Reuters Insider Filings database on WRDS
# (schema tr_insiders). Table 1 holds the "non-derivative" transactions
# reported on SEC Forms 3/4/5, i.e. trades in the stock itself (Table 2 is
# options and other derivatives, which the paper does not use).
#
# The paper uses only OPEN-MARKET purchases and sales, which are transaction
# codes 'P' (purchase) and 'S' (sale). We filter on those in SQL. Amended
# filings (Form 4/A) are in the same table and are flagged, so we download
# them too and sort out originals vs. amendments in 02.02.
#
# Output: DATA_PATH/01.04_tr_insiders_table1.parquet
# =============================================================================

source("code/00.01-Setup.R")
if (!exists("wrds") || !dbIsValid(wrds)) wrds <- connect_wrds()

# ---- 1. Look before you download ---------------------------------------------
# Column names on WRDS occasionally change. This query lists the columns that
# actually exist, so you can see them before pulling millions of rows.
tr_cols <- dbGetQuery(wrds, "
  SELECT column_name, data_type
  FROM information_schema.columns
  WHERE table_schema = 'tr_insiders' AND table_name = 'table1'
  ORDER BY ordinal_position
")
print(tr_cols)

# ---- 2. Choose the columns we want -------------------------------------------
#   personid  Thomson's id for the insider (a person, stable across firms).
#   owner     insider's name (handy for eyeballing, not used in the analysis).
#   cusip6 + cusip2  together form the 8-digit CUSIP of the firm's stock.
#   rolecode1-4  insider's role(s): CEO, CFO, director (D), officer, 10% owner...
#   trandate  date of the trade (what we classify on).
#   fdate     date the filing was received by the SEC.
#   trancode  'P' purchase, 'S' sale.
#   acqdisp   'A' acquired / 'D' disposed (a cross-check on trancode).
#   shares, tprice  number of shares and price per share.
#   cleanse   Thomson's data-quality flag (see 02.02).
#   amend     marks amended filings.
#   formtype  3, 4, 5 ... ; dcn/seqnum identify the filing and the line.
wanted <- c("personid", "owner", "cusip6", "cusip2", "ticker", "cname",
            "rolecode1", "rolecode2", "rolecode3", "rolecode4",
            "trandate", "fdate", "trancode", "acqdisp", "shares", "tprice",
            "sharesheld", "ownership", "cleanse", "amend", "formtype",
            "dcn", "seqnum")

missing_cols <- setdiff(wanted, tr_cols$column_name)
if (length(missing_cols) > 0) {
  message("These columns are not in tr_insiders.table1 and will be skipped: ",
          paste(missing_cols, collapse = ", "),
          "\nLook at the printed column list above for their new names.")
}
keep_cols <- intersect(wanted, tr_cols$column_name)

# ---- 3. Download -------------------------------------------------------------
# This is the big pull (a few million rows); it can take several minutes.
tr_sql <- sprintf("
  SELECT %s
  FROM tr_insiders.table1
  WHERE trancode IN ('P', 'S')
    AND trandate BETWEEN '%s' AND '%s'
", paste(keep_cols, collapse = ", "), insider_start, insider_end)

tr_raw <- dbGetQuery(wrds, tr_sql)
cat("Insider rows downloaded:", nrow(tr_raw), "\n")

# Quick look at what we got: how many purchases vs sales, and how many rows
# carry each data-quality flag and amendment flag.
print(count(tr_raw, trancode))
if ("cleanse" %in% names(tr_raw)) print(count(tr_raw, cleanse, sort = TRUE))
if ("amend"   %in% names(tr_raw)) print(count(tr_raw, amend,   sort = TRUE))

write_parquet(tr_raw, out_file("01.04", "tr_insiders_table1"))

# All downloads are done; close the connection politely.
dbDisconnect(wrds)

# =============================================================================
# 02.02-Clean-Insider-Trades.R
# -----------------------------------------------------------------------------
# Turn the raw Thomson Reuters rows into a clean list of open-market insider
# trades, each tagged with a CRSP permno. Steps:
#   1. keep good-quality P/S rows,
#   2. let amended filings replace the originals they correct,
#   3. drop duplicates,
#   4. match the CUSIP to a CRSP permno,
#   5. collapse to one "trade" per insider-stock-day-direction,
#   6. compute trade size relative to shares outstanding.
#
# Output: DATA_PATH/02.02_insider_trades.parquet
# =============================================================================

source("code/00.01-Setup.R")

tr    <- read_parquet(out_file("01.04", "tr_insiders_table1"))
names_ <- read_parquet(out_file("02.01", "crsp_names"))
crsp  <- read_parquet(out_file("02.01", "crsp_firm_month"))

cat("Raw rows:", nrow(tr), "\n")

# If WRDS did not have one of the flag columns (01.04 tells you), create an
# empty one so the code below still runs; an empty flag simply filters nothing.
for (col in c("cleanse", "amend", "acqdisp", "tprice", "rolecode1")) {
  if (!col %in% names(tr)) tr[[col]] <- NA
}

# ---- 1. Basic filters --------------------------------------------------------
# cleanse is Thomson's quality flag. The common choice in the literature is to
# keep only:
#   'R' = verified through all of Thomson's checks
#   'H' = cleansed with a very high level of confidence
# and drop lower-confidence / improbable / duplicate records. Run
# count(tr, cleanse) to see how many rows each code has; if you want to try a
# looser filter, add codes here and see how the tables move.
keep_cleanse <- c("R", "H")

tr <- tr %>%
  mutate(
    trandate = as.Date(trandate),
    fdate    = as.Date(fdate),
    cusip8   = paste0(cusip6, cusip2)
  ) %>%
  filter(
    trancode %in% c("P", "S"),
    all(is.na(cleanse)) | cleanse %in% keep_cleanse,
    !is.na(personid), !is.na(cusip6), !is.na(cusip2),
    !is.na(trandate),
    trandate >= insider_start, trandate <= insider_end,
    !is.na(shares), shares > 0,
    # A purchase should be an acquisition and a sale a disposal. When the two
    # flags disagree the row is probably miscoded, so drop it.
    is.na(acqdisp) | (trancode == "P" & acqdisp == "A") | (trancode == "S" & acqdisp == "D")
  )
cat("After quality filters:", nrow(tr), "\n")

# ---- 2. Amendments -----------------------------------------------------------
# An amended filing (Form 4/A) corrects an earlier Form 4. If we kept both, the
# same trade would be counted twice (possibly with different share numbers).
# Rule: group rows by insider, stock, trade date and direction. If any filing
# in that group is an amendment, keep only the rows from the LATEST amended
# filing (the most recent correction) and drop everything else in the group.
# Groups with no amendment are left alone.
#
# Check count(tr, amend) first: we treat any non-blank value other than "N"
# as "this row comes from an amendment". If the printout shows a different
# coding, adjust is_amend below.
trade_key <- c("personid", "cusip8", "trandate", "trancode")

tr <- tr %>% mutate(is_amend = !is.na(amend) & amend != "" & amend != "N")

# Amendments are a small share of rows, so we find the latest amendment date
# for each affected group in a small separate table...
latest_amend <- tr %>%
  filter(is_amend) %>%
  group_by(across(all_of(trade_key))) %>%
  summarise(latest_amd = max(fdate), .groups = "drop")

# ...and join it back. Rows in groups without an amendment get NA and are kept.
tr <- tr %>%
  left_join(latest_amend, by = trade_key) %>%
  filter(is.na(latest_amd) | (is_amend & fdate == latest_amd)) %>%
  select(-latest_amd)
cat("After handling amendments:", nrow(tr), "\n")

# ---- 3. Exact duplicates -----------------------------------------------------
# The same line sometimes appears twice (re-filed, or reported by two related
# owners under the same personid). Same person, stock, day, direction, shares
# and price = same trade.
tr <- tr %>% distinct(personid, cusip8, trandate, trancode, shares, tprice, .keep_all = TRUE)
cat("After removing duplicates:", nrow(tr), "\n")

# ---- 4. CUSIP -> permno ------------------------------------------------------
# Match the 8-digit CUSIP to CRSP's historical CUSIP (ncusip) whose name
# window contains the trade date.
cusip_link <- names_ %>%
  filter(!is.na(ncusip)) %>%
  select(permno, ncusip, namedt, nameendt)

tr_dated <- tr %>%
  inner_join(cusip_link,
             by = join_by(cusip8 == ncusip, between(trandate, namedt, nameendt))) %>%
  select(-namedt, -nameendt) %>%
  # if two permnos match (very rare), keep the first so no trade is doubled
  distinct(personid, cusip8, trandate, trancode, shares, tprice, .keep_all = TRUE)

# Fallback: some filings carry a CUSIP whose CRSP window does not quite cover
# the trade date (e.g. filed just after a name change). If that CUSIP points to
# exactly ONE permno ever, use it.
unique_cusip <- cusip_link %>%
  distinct(ncusip, permno) %>%
  group_by(ncusip) %>% filter(n() == 1) %>% ungroup()

tr_fallback <- tr %>%
  anti_join(tr_dated, by = c("personid", "cusip8", "trandate", "trancode", "shares", "tprice")) %>%
  inner_join(unique_cusip, by = c("cusip8" = "ncusip"))

n_before_match <- nrow(tr)
tr <- bind_rows(tr_dated, tr_fallback)
cat("Matched to a CRSP permno:", nrow(tr),
    sprintf("(%.1f%% of cleaned rows)\n", 100 * nrow(tr) / n_before_match))

# ---- 5. One trade per insider-stock-day-direction ----------------------------
# A single Form 4 often lists one purchase split into several lines (e.g. 300
# shares at $10.01 and 200 at $10.02). Economically that is one decision, so we
# add the lines up. "Trade" from here on means: one insider, one stock, one
# day, one direction (buy or sell).
trades <- tr %>%
  mutate(dir = if_else(trancode == "P", "buy", "sell")) %>%
  group_by(personid, permno, trandate, dir) %>%
  summarise(
    shares  = sum(shares),
    value   = sum(shares * tprice, na.rm = TRUE),
    n_lines = n(),
    rolecode1 = first(rolecode1),
    .groups = "drop"
  ) %>%
  mutate(
    year  = year(trandate),
    month = month(trandate),
    mi    = month_index(trandate)
  )

# ---- 6. Keep CRSP common stocks and compute trade size -----------------------
# Trade size in basis points of shares outstanding:
#   shares traded / (shrout * 1000) * 10,000      (shrout is in thousands)
# Joining to the CRSP firm-month file also drops trades in securities that are
# not common stocks on NYSE/AMEX/NASDAQ, because those were removed in 02.01.
trades <- trades %>%
  inner_join(crsp %>% select(permno, mi, shrout), by = c("permno", "mi")) %>%
  mutate(size_bps = shares / (shrout * 1000) * 1e4) %>%
  select(-shrout)

cat("Final trades:", nrow(trades), "\n")
print(count(trades, dir))
write_parquet(trades, out_file("02.02", "insider_trades"))

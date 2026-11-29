# =============================================================================
# 01.01-Download-CRSP-Monthly.R
# -----------------------------------------------------------------------------
# What we need from CRSP and why:
#   * crsp.msf       monthly stock file: returns, price, shares outstanding.
#                    Returns are our dependent variable in Table II; price x
#                    shares gives market cap (Size) and the denominator of B/M.
#   * crsp.msenames  name/identifier history: share code, exchange code and the
#                    historical CUSIP. We use share/exchange codes to keep only
#                    common stocks, and the CUSIP to match insider filings
#                    (which only carry a CUSIP) to a CRSP PERMNO.
#   * crsp.msedelist delisting returns. When a stock is delisted its last
#                    return is often missing from msf; ignoring it makes
#                    returns look too good (survivorship bias).
#
# Output (DATA_PATH): 01.01_crsp_msf.parquet, 01.01_crsp_msenames.parquet,
#                      01.01_crsp_msedelist.parquet
# =============================================================================

source("code/00.01-Setup.R")

# Reuse an open connection if you already have one (saves a Duo push).
if (!exists("wrds") || !dbIsValid(wrds)) wrds <- connect_wrds()

# ---- 1. Monthly stock file ---------------------------------------------------
# permno = CRSP's permanent security id (it never changes, unlike tickers).
# ret    = holding-period return including dividends.
# prc    = price; CRSP stores it as NEGATIVE when it is a bid/ask midpoint
#          rather than a trade, so we take abs() later.
# shrout = shares outstanding, in THOUSANDS.
# The date filter is done inside SQL so WRDS only sends us the rows we need.
msf_sql <- sprintf("
  SELECT permno, permco, date, ret, retx, prc, shrout, vol
  FROM crsp.msf
  WHERE date BETWEEN '%s' AND '%s'
", crsp_start, crsp_end)

crsp_msf <- dbGetQuery(wrds, msf_sql)
cat("crsp.msf rows:", nrow(crsp_msf), "\n")   # expect roughly 2.5 million
write_parquet(crsp_msf, out_file("01.01", "crsp_msf"))

# ---- 2. Names file -----------------------------------------------------------
# Each row is a period [namedt, nameendt] over which a permno had a given
# share code, exchange code, CUSIP, ticker, name. We keep every row that
# overlaps our sample window.
#   shrcd 10/11 = ordinary common shares (drops ADRs, REITs, funds, units).
#   exchcd 1/2/3 = NYSE / AMEX / NASDAQ.
#   ncusip      = the CUSIP the security had AT THAT TIME (historical CUSIP).
#                 Insider filings report the CUSIP at the time of the trade,
#                 so this is the right one to match on.
names_sql <- sprintf("
  SELECT permno, namedt, nameendt, shrcd, exchcd, siccd, ncusip, ticker, comnam
  FROM crsp.msenames
  WHERE nameendt >= '%s' AND namedt <= '%s'
", crsp_start, crsp_end)

crsp_names <- dbGetQuery(wrds, names_sql)
cat("crsp.msenames rows:", nrow(crsp_names), "\n")
write_parquet(crsp_names, out_file("01.01", "crsp_msenames"))

# ---- 3. Delisting returns ----------------------------------------------------
delist_sql <- sprintf("
  SELECT permno, dlstdt, dlret, dlstcd
  FROM crsp.msedelist
  WHERE dlstdt BETWEEN '%s' AND '%s'
", crsp_start, crsp_end)

crsp_delist <- dbGetQuery(wrds, delist_sql)
cat("crsp.msedelist rows:", nrow(crsp_delist), "\n")
write_parquet(crsp_delist, out_file("01.01", "crsp_msedelist"))

# Note: in 2024 CRSP moved to a new format ("CIZ", tables like crsp.msf_v2).
# The legacy tables used here still cover our 1984-2008 window. If WRDS ever
# removes them, the error will say the relation does not exist; that is the
# signal to switch to the _v2 tables.

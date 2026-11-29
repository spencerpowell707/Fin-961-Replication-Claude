# =============================================================================
# 01.03-Download-Compustat-Quarterly.R
# -----------------------------------------------------------------------------
# Book equity comes from Compustat. We use QUARTERLY data (comp.fundq) so that
# book-to-market is updated every quarter instead of once a year, which keeps
# B/M closer to the month in which the insider trades.
#
# Output: DATA_PATH/01.03_comp_fundq.parquet
# =============================================================================

source("code/00.01-Setup.R")
if (!exists("wrds") || !dbIsValid(wrds)) wrds <- connect_wrds()

# Variables:
#   datadate = fiscal quarter end date.
#   rdq      = date the quarter's earnings were actually announced. Before
#              that date the market could not know this book value, so we
#              only use it from rdq onward (avoids look-ahead bias).
#   seqq     = stockholders' equity.
#   ceqq     = common equity (backup if seqq is missing).
#   txditcq  = deferred taxes and investment tax credit (added back, as in
#              Fama-French book equity).
#   pstkq    = preferred stock (subtracted: it belongs to preferred holders,
#              not common shareholders).
#   atq, ltq = total assets and liabilities (last-resort backup: A - L).
#
# The four WHERE filters are the standard Compustat "screens" that give one
# clean row per firm-quarter:
#   indfmt='INDL'  industrial format (not the financial-services layout)
#   datafmt='STD'  standardized data (not restated)
#   popsrc='D'     domestic population (US/Canada)
#   consol='C'     consolidated statements
fundq_sql <- "
  SELECT gvkey, datadate, fyearq, fqtr, rdq,
         seqq, ceqq, txditcq, pstkq, atq, ltq
  FROM comp.fundq
  WHERE indfmt = 'INDL'
    AND datafmt = 'STD'
    AND popsrc = 'D'
    AND consol = 'C'
    AND datadate BETWEEN '1983-01-01' AND '2008-12-31'
"

comp_fundq <- dbGetQuery(wrds, fundq_sql)
cat("comp.fundq rows:", nrow(comp_fundq), "\n")
write_parquet(comp_fundq, out_file("01.03", "comp_fundq"))

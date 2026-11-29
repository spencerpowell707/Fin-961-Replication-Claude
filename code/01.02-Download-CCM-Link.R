# =============================================================================
# 01.02-Download-CCM-Link.R
# -----------------------------------------------------------------------------
# Compustat identifies firms by GVKEY; CRSP identifies securities by PERMNO.
# The CRSP/Compustat Merged (CCM) link table says which GVKEY goes with which
# PERMNO, and over which dates. We need it to attach book equity (Compustat)
# to market equity and returns (CRSP).
#
# Output: DATA_PATH/01.02_ccm_link.parquet
# =============================================================================

source("code/00.01-Setup.R")
if (!exists("wrds") || !dbIsValid(wrds)) wrds <- connect_wrds()

# Which links to keep (the standard choice in the literature):
#   linktype 'LU' = link verified by CRSP using Compustat data
#   linktype 'LC' = link researched and confirmed by CRSP
#   (others, e.g. 'LD' duplicates or 'NR' not researched, are less reliable)
#   linkprim 'P'  = primary security of the firm
#   linkprim 'C'  = primary, as chosen by CRSP when Compustat had none
# linkenddt is missing (NULL) when the link is still active; we fill that in
# during cleaning.
ccm_sql <- "
  SELECT gvkey, lpermno AS permno, linktype, linkprim, linkdt, linkenddt
  FROM crsp.ccmxpf_lnkhist
  WHERE linktype IN ('LU', 'LC')
    AND linkprim IN ('P', 'C')
    AND lpermno IS NOT NULL
"

ccm_link <- dbGetQuery(wrds, ccm_sql)
cat("CCM link rows:", nrow(ccm_link), "\n")
write_parquet(ccm_link, out_file("01.02", "ccm_link"))

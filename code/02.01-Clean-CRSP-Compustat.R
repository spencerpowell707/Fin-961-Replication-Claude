# =============================================================================
# 02.01-Clean-CRSP-Compustat.R
# -----------------------------------------------------------------------------
# Goal: one row per stock (permno) per month with everything the tables need:
#   ret         return in the month (in %), delisting-adjusted
#   ret_lead1   NEXT month's return (in %)      -> Table II dependent variable
#   ret_12_2    cumulative return over months t-11..t-1 (in %), i.e. the
#               "past year" excluding the most recent month  -> Table II control
#   me          market equity in $ millions     -> Size
#   bm          book-to-market                  -> BM
#   size_pct, bm_pct  cross-sectional percentiles  -> Table I Panel A
#
# Timing convention used in every later script:
#   insiders trade in month t; we measure Size, BM, ret and ret_12_2 at the end
#   of month t and ask whether they predict the return in month t+1.
#
# Output: DATA_PATH/02.01_crsp_firm_month.parquet
#         DATA_PATH/02.01_crsp_names.parquet (for CUSIP matching in 02.02)
# =============================================================================

source("code/00.01-Setup.R")

msf    <- read_parquet(out_file("01.01", "crsp_msf"))
names_ <- read_parquet(out_file("01.01", "crsp_msenames"))
delist <- read_parquet(out_file("01.01", "crsp_msedelist"))
fundq  <- read_parquet(out_file("01.03", "comp_fundq"))
ccm    <- read_parquet(out_file("01.02", "ccm_link"))

# ---- 1. Keep common stocks on the three major exchanges ----------------------
# A permno's share code / exchange can change over time, so we match each
# monthly row to the names-file row whose [namedt, nameendt] window contains
# that month's date. join_by(between()) does exactly that "date inside a
# window" match.
names_ <- names_ %>%
  mutate(nameendt = coalesce(nameendt, as.Date("2099-12-31")))

crsp <- msf %>%
  inner_join(
    names_ %>% select(permno, namedt, nameendt, shrcd, exchcd),
    by = join_by(permno, between(date, namedt, nameendt))
  ) %>%
  filter(shrcd %in% c(10, 11), exchcd %in% c(1, 2, 3)) %>%
  select(-namedt, -nameendt) %>%
  mutate(mi = month_index(date)) %>%
  distinct(permno, mi, .keep_all = TRUE)   # guard against overlapping name rows

# ---- 2. Delisting-adjusted returns -------------------------------------------
# If a stock delists in month t, its true return that month combines the last
# trading return (ret) and the delisting return (dlret):
#     (1 + ret) * (1 + dlret) - 1
# If ret is missing but dlret exists, the delisting return IS the month's
# return.
delist <- delist %>%
  filter(!is.na(dlret)) %>%
  transmute(permno, mi = month_index(dlstdt), dlret) %>%
  distinct(permno, mi, .keep_all = TRUE)

crsp <- crsp %>%
  left_join(delist, by = c("permno", "mi")) %>%
  mutate(
    ret = case_when(
      !is.na(ret) & !is.na(dlret) ~ (1 + ret) * (1 + dlret) - 1,
      is.na(ret)  & !is.na(dlret) ~ dlret,
      TRUE                        ~ ret
    )
  ) %>%
  select(-dlret)

# ---- 3. Market equity --------------------------------------------------------
# abs(prc) because negative prices are bid/ask midpoints (see 01.01).
# shrout is in thousands, so price * shrout / 1000 is in $ millions.
crsp <- crsp %>%
  mutate(me = abs(prc) * shrout / 1000,
         me = if_else(me > 0, me, NA_real_))

# ---- 4. Past and future returns ----------------------------------------------
# (a) Past year excluding last month. First, for every month, add up
#     log(1 + ret) over that month and the 10 before it (11 months). Summing
#     logs and then exponentiating is the same as compounding returns. We only
#     accept the window if all 11 months are there with no missing returns.
crsp <- crsp %>%
  arrange(permno, mi) %>%
  group_by(permno) %>%
  mutate(cum11_log = slide_index_dbl(
    log1p(ret), mi,
    ~ if (length(.x) == 11 && !anyNA(.x)) sum(.x) else NA_real_,
    .before = 10
  )) %>%
  ungroup()

# (b) We want, for month t, the window that ENDS at t-1 (months t-11..t-1),
#     and the return of month t+1. The cleanest way: make shifted copies of
#     the table and join them back on (permno, mi). Shifting mi by +1 means
#     "the value from last month now sits on this month's row".
#     Joining on the month number (instead of using lag()) is safer because a
#     stock with a gap in its history will correctly get NA instead of the
#     return from some unrelated earlier month.
past_year <- crsp %>% transmute(permno, mi = mi + 1L, ret_12_2 = expm1(cum11_log))
next_ret  <- crsp %>% transmute(permno, mi = mi - 1L, ret_lead1 = ret)

crsp <- crsp %>%
  left_join(past_year, by = c("permno", "mi")) %>%
  left_join(next_ret,  by = c("permno", "mi")) %>%
  select(-cum11_log)

# ---- 5. Book equity from Compustat quarterly ---------------------------------
# Book equity (BE) = shareholders' equity + deferred taxes - preferred stock.
# If seqq is missing we rebuild shareholders' equity from common equity plus
# preferred stock, and failing that from assets minus liabilities.
be <- fundq %>%
  mutate(
    she = coalesce(seqq, ceqq + coalesce(pstkq, 0), atq - ltq),
    be  = she + coalesce(txditcq, 0) - coalesce(pstkq, 0),
    # When could investors first see this number? On the earnings
    # announcement date (rdq). If rdq is missing, assume 3 months after the
    # quarter ends, a conservative rule of thumb.
    avail_date = coalesce(rdq, datadate %m+% months(3)),
    avail_mi   = month_index(avail_date)
  ) %>%
  filter(!is.na(be)) %>%
  # A firm can have two rows for the same datadate when it changes fiscal
  # year; keep one.
  arrange(gvkey, datadate, desc(fyearq)) %>%
  distinct(gvkey, datadate, .keep_all = TRUE) %>%
  select(gvkey, datadate, avail_mi, be)

# Attach permno with the CCM link, using only links valid on the datadate.
ccm <- ccm %>% mutate(linkenddt = coalesce(linkenddt, as.Date("2099-12-31")))

be <- be %>%
  inner_join(ccm %>% select(gvkey, permno, linkdt, linkenddt),
             by = join_by(gvkey, between(datadate, linkdt, linkenddt))) %>%
  select(permno, datadate, avail_mi, be) %>%
  # If several quarters become public in the same month, use the newest one.
  arrange(permno, avail_mi, desc(datadate)) %>%
  distinct(permno, avail_mi, .keep_all = TRUE)

# For each CRSP month, take the most recent BE that was already public.
# closest(mi >= avail_mi) = "the latest avail_mi that is not after this month".
crsp <- crsp %>%
  left_join(be, by = join_by(permno, closest(mi >= avail_mi))) %>%
  # Do not use a book value that is more than a year old (stale or the firm
  # stopped reporting).
  mutate(be = if_else(!is.na(datadate) & date - datadate <= 365 + 90, be, NA_real_),
         bm = be / me) %>%
  select(-avail_mi, -datadate)

# ---- 6. Percentiles ----------------------------------------------------------
# Table I reports size and B/M percentiles: where does a firm rank relative
# to all CRSP common stocks in the same month (0 = smallest, 100 = largest)?
# For B/M we rank only among firms whose B/M passes the paper's screen
# (positive and at most 100).
crsp <- crsp %>%
  group_by(mi) %>%
  mutate(size_pct = 100 * percent_rank(me)) %>%
  ungroup() %>%
  mutate(bm_ok = !is.na(bm) & bm > 0 & bm <= 100) %>%
  group_by(mi, bm_ok) %>%
  mutate(bm_pct = if_else(bm_ok, 100 * percent_rank(bm), NA_real_)) %>%
  ungroup()

# ---- 7. Put returns in percent and save --------------------------------------
# The paper's Table II coefficients are in percent (e.g. 0.90 = 90 bps), so
# we express all returns in percent here once.
crsp <- crsp %>%
  mutate(across(c(ret, ret_lead1, ret_12_2), ~ 100 * .x)) %>%
  select(permno, date, mi, shrcd, exchcd, prc, shrout, me, be, bm, bm_ok,
         size_pct, bm_pct, ret, ret_lead1, ret_12_2)

summary(crsp %>% select(me, bm, ret, ret_lead1, ret_12_2))
write_parquet(crsp, out_file("02.01", "crsp_firm_month"))

# The names file is also needed to turn insider CUSIPs into permnos.
write_parquet(names_, out_file("02.01", "crsp_names"))

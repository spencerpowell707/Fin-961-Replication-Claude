# =============================================================================
# 02.03-Classify-Routine-Opportunistic.R
# -----------------------------------------------------------------------------
# The heart of the paper (Section II). At the start of each calendar year Y
# (1989-2007) we look at each insider's trades in the three previous years:
#
#   * Partitionable: the insider traded at least once in EACH of Y-1, Y-2, Y-3.
#     Only these insiders can be classified; everyone else is "unclassified".
#   * Routine: partitionable AND at some point in their past history they
#     traded in the same calendar month (say April) three years in a row.
#     (See sticky_routine in step 3 for the stricter rolling version.)
#   * Opportunistic: partitionable but no such pattern.
#
# Every trade the insider makes during year Y then inherits that label:
# a "routine trade" is any trade by a routine trader, even if it is not in
# their usual month (that stricter, trade-level version is the paper's
# Table III, not needed here).
#
# "A trade" counts both buys and sells, and we look at the insider (personid)
# across all firms they trade, following the paper's insider-level wording.
#
# Output: DATA_PATH/02.03_insider_class.parquet   (personid x year labels)
#         DATA_PATH/02.03_insider_trades_classified.parquet
# =============================================================================

source("code/00.01-Setup.R")

trades <- read_parquet(out_file("02.02", "insider_trades"))

# ---- 1. Which months and years did each insider trade in? --------------------
# We only care WHETHER they traded, not how much, so keep distinct combos.
ins_month <- trades %>% distinct(personid, year, month)
ins_year  <- trades %>% distinct(personid, year)

# ---- 2. Partitionable insiders -----------------------------------------------
# Trick: to ask "did this insider also trade in the year before?", shift a
# copy of the table forward by one year and semi_join. semi_join keeps rows of
# the left table that have a match in the right table (without adding
# columns). Doing it for +1 and +2 years leaves (personid, year = y) rows where
# the insider traded in y, y-1 and y-2. Those insiders are partitionable in
# year y + 1.
partitionable <- ins_year %>%
  semi_join(ins_year %>% mutate(year = year + 1L), by = c("personid", "year")) %>%
  semi_join(ins_year %>% mutate(year = year + 2L), by = c("personid", "year")) %>%
  transmute(personid, class_year = year + 1L)

# ---- 3. Routine insiders -----------------------------------------------------
# Same trick but at the (year, month) level: keep (personid, y, m) if the
# insider also traded in month m of y-1 and of y-2. Any surviving month means
# a three-year same-month streak ending in y, so the insider is routine in
# y + 1.
streak_end <- ins_month %>%
  semi_join(ins_month %>% mutate(year = year + 1L), by = c("personid", "year", "month")) %>%
  semi_join(ins_month %>% mutate(year = year + 2L), by = c("personid", "year", "month")) %>%
  distinct(personid, year)

# Should "routine" stick once earned?
#   sticky_routine = TRUE  (baseline): the paper classifies "based on their
#     past history of trades", and its footnote 10 describes letting insiders
#     "switch back and forth" each year as a separate ROBUSTNESS version. So in
#     the baseline, once an insider has shown a three-year same-month streak,
#     they stay routine in every later year they are partitionable.
#   sticky_routine = FALSE: re-check only the last three years every year
#     (footnote 10's rolling version). On our data this gives about 36%
#     routine instead of about 47%.
sticky_routine <- TRUE

if (sticky_routine) {
  # first year after the insider's earliest streak; routine from then on
  first_routine <- streak_end %>%
    group_by(personid) %>%
    summarise(first_class_year = min(year) + 1L, .groups = "drop")
  routine <- partitionable %>%
    inner_join(first_routine, by = "personid") %>%
    filter(class_year >= first_class_year) %>%
    transmute(personid, class_year, routine = TRUE)
} else {
  routine <- streak_end %>% transmute(personid, class_year = year + 1L, routine = TRUE)
}

# ---- 4. Put the labels together ----------------------------------------------
# Every partitionable insider-year is routine if it appears in `routine`,
# otherwise opportunistic. (A routine streak always implies partitionable, so
# nothing is lost by starting from `partitionable`.)
insider_class <- partitionable %>%
  left_join(routine, by = c("personid", "class_year")) %>%
  mutate(type = if_else(coalesce(routine, FALSE), "routine", "opportunistic")) %>%
  select(personid, class_year, type) %>%
  filter(class_year >= table_start_year, class_year <= table_end_year)

print(count(insider_class, type))

# ---- 5. Label each trade -----------------------------------------------------
# A trade in year Y gets the label its insider was given for year Y. Trades by
# insiders with no label that year stay NA = "unclassified".
trades_cls <- trades %>%
  filter(year >= table_start_year, year <= table_end_year) %>%
  left_join(insider_class, by = c("personid", "year" = "class_year"))

# ---- 6. Sanity check against the paper ---------------------------------------
# Paper (Table I): 64.44% of buys and 52.02% of sells are routine, 54.81%
# overall, among classified trades.
check <- trades_cls %>%
  filter(!is.na(type)) %>%
  group_by(dir) %>%
  summarise(n = n(), pct_routine = 100 * mean(type == "routine"), .groups = "drop") %>%
  bind_rows(
    trades_cls %>% filter(!is.na(type)) %>%
      summarise(dir = "all", n = n(), pct_routine = 100 * mean(type == "routine"))
  )
print(check)
cat(sprintf("Share of 1989-2007 trades that are classified: %.1f%%\n",
            100 * mean(!is.na(trades_cls$type))))

write_parquet(insider_class, out_file("02.03", "insider_class"))
write_parquet(trades_cls,    out_file("02.03", "insider_trades_classified"))

# =============================================================================
# 03.01-Firm-Month-Panel.R
# -----------------------------------------------------------------------------
# Build the regression sample for Table II: one row per firm (permno) and
# month t in which at least one CLASSIFIED insider (routine or opportunistic)
# traded. On each row:
#   opp_buy, rout_buy, opp_sell, rout_sell   = 1 if any such trade in month t
#   ret_lead1                                = return in month t+1 (in %)
#   size  = log(market equity at end of t)
#   bm    = log(book-to-market at end of t), only for 0 < B/M <= 100
#   ret   = return in month t ("past month" relative to t+1)
#   ret_12_2 = return over t-11..t-1 ("past year, skipping last month")
#
# Why only months with a classified trade? In the paper every column of
# Table II has the same 48,460 observations, and the coefficients are read as
# "relative to all insider trades". So the comparison group is firm-months
# where some classified insider traded, but not the kind in the dummy.
#
# Output: DATA_PATH/03.01_firm_month_panel.parquet
# =============================================================================

source("code/00.01-Setup.R")

trades_cls <- read_parquet(out_file("02.03", "insider_trades_classified"))
crsp       <- read_parquet(out_file("02.01", "crsp_firm_month"))

# ---- 1. Collapse trades to firm-months ---------------------------------------
# For each firm-month we count trades of each kind; the dummies are just
# "count > 0". Keeping the counts lets you try intensity versions later.
firm_month <- trades_cls %>%
  filter(!is.na(type)) %>%
  group_by(permno, mi) %>%
  summarise(
    n_opp_buy   = sum(type == "opportunistic" & dir == "buy"),
    n_rout_buy  = sum(type == "routine"       & dir == "buy"),
    n_opp_sell  = sum(type == "opportunistic" & dir == "sell"),
    n_rout_sell = sum(type == "routine"       & dir == "sell"),
    .groups = "drop"
  ) %>%
  mutate(
    opp_buy   = as.integer(n_opp_buy   > 0),
    rout_buy  = as.integer(n_rout_buy  > 0),
    opp_sell  = as.integer(n_opp_sell  > 0),
    rout_sell = as.integer(n_rout_sell > 0)
  )

# ---- 2. Attach returns and firm characteristics ------------------------------
panel <- firm_month %>%
  inner_join(crsp, by = c("permno", "mi")) %>%
  mutate(
    yrmon = format(date, "%Y-%m"),   # month label, used as the fixed effect
    size  = log(me),
    bm_log = log(if_else(bm_ok, bm, NA_real_))   # screen first, then log
  )

# ---- 3. Sample screens -------------------------------------------------------
# Keep rows where every regression variable exists. This is the paper's
# B/M screen too: negative B/M or B/M above 100 are treated as data errors.
cat("Firm-months with a classified trade:", nrow(panel), "\n")

panel <- panel %>%
  filter(!is.na(ret_lead1), !is.na(size), !is.na(bm_log),
         !is.na(ret), !is.na(ret_12_2))

cat("After requiring all variables (paper: 48,460):", nrow(panel), "\n")
print(summarise(panel, across(c(opp_buy, rout_buy, opp_sell, rout_sell), mean)))

write_parquet(panel, out_file("03.01", "firm_month_panel"))

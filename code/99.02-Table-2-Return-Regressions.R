# =============================================================================
# 99.02-Table-2-Return-Regressions.R
# -----------------------------------------------------------------------------
# Rebuild Table II: pooled regressions of next-month return (in %) on dummies
# for routine / opportunistic buys and sells in the current month, with
# controls for Size, BM, past-month return and past-year return.
#
#   Columns 1-2: buy dummies only     (2 adds month fixed effects)
#   Columns 3-4: sell dummies only    (4 adds month fixed effects)
#   Columns 5-6: all four dummies     (6 adds month fixed effects)
# Standard errors are clustered by firm in every column.
#
# Output: TABLE_PATH/99.02_table2_routine_opportunistic.docx
#         TABLE_PATH/99.02_table2_diff_tests.csv
# =============================================================================

source("code/00.01-Setup.R")

panel <- read_parquet(out_file("03.01", "firm_month_panel"))

# ---- 1. What the regression is doing -----------------------------------------
# ret_lead1 = a + b1*OppBuy + b2*RoutBuy + controls + (month effect) + error
#
# * Coefficient on OppBuy = how much higher next month's return is, in
#   percentage points, for firm-months with an opportunistic buy, compared with
#   other firm-months that had some classified insider trade.
# * Month fixed effects (| yrmon) give every calendar month its own intercept.
#   That soaks up market-wide moves (e.g. October 1987) so the dummies are
#   compared only with other firms in the same month.
# * cluster = ~permno: one firm's errors are likely correlated over time, so
#   we let them be. This widens SEs relative to plain OLS and is what the
#   paper does.
controls <- "size + bm_log + ret + ret_12_2"

f_buy  <- as.formula(paste("ret_lead1 ~ opp_buy + rout_buy +", controls))
f_sell <- as.formula(paste("ret_lead1 ~ opp_sell + rout_sell +", controls))
f_all  <- as.formula(paste("ret_lead1 ~ opp_buy + rout_buy + opp_sell + rout_sell +", controls))

# Adding "| yrmon" to a fixest formula = include month fixed effects.
add_fe <- function(f) as.formula(paste(deparse(f, width.cutoff = 500), "| yrmon"))

models <- list(
  "(1)" = feols(f_buy,          data = panel, cluster = ~permno),
  "(2)" = feols(add_fe(f_buy),  data = panel, cluster = ~permno),
  "(3)" = feols(f_sell,         data = panel, cluster = ~permno),
  "(4)" = feols(add_fe(f_sell), data = panel, cluster = ~permno),
  "(5)" = feols(f_all,          data = panel, cluster = ~permno),
  "(6)" = feols(add_fe(f_all),  data = panel, cluster = ~permno)
)

etable(models)   # quick look in the console

# ---- 2. Is opportunistic different from routine? -----------------------------
# The paper's key test: b(OppBuy) - b(RoutBuy) = 0 ? We do it by hand so you
# can see the mechanics. For two coefficients with clustered covariance V:
#   difference   d     = b1 - b2
#   its variance Var(d) = V11 + V22 - 2*V12
#   F statistic (one restriction) = d^2 / Var(d), which is a t-stat squared.
# Paper, column 2: buys diff 0.76, F = 10.07; column 4: sells diff -0.82,
# F = 29.30; column 6: F = 10.32 (buys) and 28.87 (sells).
diff_test <- function(m, a, b) {
  bhat <- coef(m); V <- vcov(m)
  d  <- unname(bhat[a] - bhat[b])
  vd <- V[a, a] + V[b, b] - 2 * V[a, b]
  Fs <- d^2 / vd
  tibble(test = paste(a, "-", b), diff = d, F = Fs,
         p = pf(Fs, 1, fixest::degrees_freedom(m, "resid"), lower.tail = FALSE))
}

tests <- bind_rows(
  diff_test(models[["(2)"]], "opp_buy",  "rout_buy")  %>% mutate(model = "(2)"),
  diff_test(models[["(4)"]], "opp_sell", "rout_sell") %>% mutate(model = "(4)"),
  diff_test(models[["(6)"]], "opp_buy",  "rout_buy")  %>% mutate(model = "(6)"),
  diff_test(models[["(6)"]], "opp_sell", "rout_sell") %>% mutate(model = "(6)")
)
print(tests)

# ---- 3. Publication-style table ----------------------------------------------
# The paper shows t-statistics in parentheses (not standard errors) and stars
# at 10/5/1%.
coef_labels <- c(
  opp_buy   = "Opportunistic Buy",
  rout_buy  = "Routine Buy",
  opp_sell  = "Opportunistic Sell",
  rout_sell = "Routine Sell",
  size      = "Size",
  bm_log    = "BM",
  ret       = "Past Month Returns",
  ret_12_2  = "Past Year Returns"
)

# Number format like the paper: two decimals, but three for tiny numbers so
# the past-year coefficient shows as 0.005 instead of 0.00.
paper_fmt <- function(x) ifelse(abs(x) < 0.01, sprintf("%.3f", x), sprintf("%.2f", x))

# Bottom rows of the table. The paper writes "Month" in a "Fixed Effects" row
# rather than Yes/No, so we add that row ourselves, plus the two F-tests
# (opportunistic minus routine) under the columns where they apply.
f_cell <- function(model, a, b) {
  t <- diff_test(models[[model]], a, b)
  sprintf("%.2f", t$F)
}
bottom_rows <- tibble(
  term  = c("Fixed Effects", "F-test: Opp. Buy = Routine Buy", "F-test: Opp. Sell = Routine Sell"),
  `(1)` = c("",      f_cell("(1)", "opp_buy", "rout_buy"), ""),
  `(2)` = c("Month", f_cell("(2)", "opp_buy", "rout_buy"), ""),
  `(3)` = c("",      "", f_cell("(3)", "opp_sell", "rout_sell")),
  `(4)` = c("Month", "", f_cell("(4)", "opp_sell", "rout_sell")),
  `(5)` = c("",      f_cell("(5)", "opp_buy", "rout_buy"), f_cell("(5)", "opp_sell", "rout_sell")),
  `(6)` = c("Month", f_cell("(6)", "opp_buy", "rout_buy"), f_cell("(6)", "opp_sell", "rout_sell"))
)

# Only the number of observations comes from the models' own statistics.
gof_rows <- list(
  list(raw = "nobs", clean = "Number of observations",
       fmt = function(x) formatC(x, format = "d", big.mark = ","))
)

# ---- 4. Write Table II to Word -------------------------------------------------
# output = "flextable" makes modelsummary hand back a flextable, which we then
# style like Table I and drop into a Word document with officer.
table2_ft <- modelsummary(
  models,
  coef_map  = coef_labels,
  estimate  = "{estimate}{stars}",
  statistic = "({statistic})",
  stars     = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  fmt       = paper_fmt,
  gof_map   = gof_rows,
  add_rows  = bottom_rows,
  notes     = "Dependent variable: next-month return (%). t-statistics in parentheses; standard errors clustered by firm. * p<0.10, ** p<0.05, *** p<0.01.",
  output    = "flextable"
) %>%
  style_word_table(num_cols = 2:7)

table2_ft   # preview in the RStudio Viewer

read_docx() %>%
  body_add_par("Table II - Performance of Routine and Opportunistic Trades", style = "heading 1") %>%
  body_add_flextable(table2_ft) %>%
  print(target = table_file("99.02", "table2_routine_opportunistic", "docx"))

# The difference tests also go to a csv so you can see the p-values.
write.csv(tests, table_file("99.02", "table2_diff_tests", "csv"), row.names = FALSE)

# Paper, for comparison (column 6): OppBuy 0.57 (2.30), RoutBuy -0.20 (-0.84),
# OppSell -0.67 (-3.37), RoutSell 0.14 (0.69), Size -0.20, BM 0.38,
# Past Month -0.05, Past Year 0.01, N = 48,460.

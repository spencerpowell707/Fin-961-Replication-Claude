# =============================================================================
# 99.01-Table-1-Summary-Stats.R
# -----------------------------------------------------------------------------
# Rebuild Table I of Cohen, Malloy and Pomorski (2012), 1989-2007, for two
# samples side by side:
#   * Insider universe       : every cleaned open-market trade.
#   * Partitionable universe : only trades by insiders we could classify
#                              (routine or opportunistic) that year.
#
# Panel A (firm level): size, size percentile, B/M, B/M percentile, buys and
#   sells per company, number of unique companies.
# Panel B (insider level): buys/sells per insider, trade size in basis points
#   of shares outstanding, % routine vs opportunistic, companies per insider.
#
# Output: TABLE_PATH/99.01_table1_summary_statistics.docx (and .csv)
# =============================================================================

source("code/00.01-Setup.R")

trades_cls <- read_parquet(out_file("02.03", "insider_trades_classified"))
crsp       <- read_parquet(out_file("02.01", "crsp_firm_month"))

universes <- list(
  partitionable = trades_cls %>% filter(!is.na(type)),
  insider       = trades_cls
)

# Small helper: a row of the table holds an average and a median.
stat_row <- function(label, x) {
  tibble(variable = label, average = mean(x, na.rm = TRUE), median = median(x, na.rm = TRUE))
}

# ---- Panel A: firm-level characteristics -------------------------------------
# Firm characteristics are averaged over the firm-months in which the sample
# has at least one trade (that is what "full-sample averages" means here).
# B/M uses only firm-months that pass the 0 < B/M <= 100 screen.
panel_a <- function(tr) {
  fm <- tr %>% distinct(permno, mi) %>% inner_join(crsp, by = c("permno", "mi"))
  fm_bm <- fm %>% filter(bm_ok)

  # Trades per company: count each firm's buys and sells over the whole
  # sample. complete() adds a zero for firms that only ever had sells (or only
  # buys) so that they still count in the average.
  per_firm <- tr %>%
    count(permno, dir) %>%
    complete(permno, dir = c("buy", "sell"), fill = list(n = 0))

  bind_rows(
    stat_row("Size ($M)",                 fm$me),
    stat_row("Size percentile",           fm$size_pct),
    stat_row("Book-to-market",            fm_bm$bm),
    stat_row("Book-to-market percentile", fm_bm$bm_pct),
    stat_row("# buys / company",  per_firm$n[per_firm$dir == "buy"]),
    stat_row("# sells / company", per_firm$n[per_firm$dir == "sell"]),
    tibble(variable = "# of unique companies", average = n_distinct(tr$permno), median = NA_real_)
  )
}

# ---- Panel B: insider-level characteristics ----------------------------------
panel_b <- function(tr, show_pct) {
  per_ins <- tr %>%
    count(personid, dir) %>%
    complete(personid, dir = c("buy", "sell"), fill = list(n = 0))
  firms_per_ins <- tr %>% distinct(personid, permno) %>% count(personid)

  buys  <- tr %>% filter(dir == "buy")
  sells <- tr %>% filter(dir == "sell")

  # Percent routine is only defined for classified trades.
  pct <- function(d, t) if (show_pct) 100 * mean(d$type == t) else NA_real_

  bind_rows(
    stat_row("# buys / insider",           per_ins$n[per_ins$dir == "buy"]),
    stat_row("Buy trade size (bps)",       buys$size_bps),
    tibble(variable = "% all buys that are routine",        average = pct(buys, "routine")),
    tibble(variable = "% all buys that are opportunistic",  average = pct(buys, "opportunistic")),
    stat_row("# sells / insider",          per_ins$n[per_ins$dir == "sell"]),
    stat_row("Sell trade size (bps)",      sells$size_bps),
    tibble(variable = "% all sells that are routine",       average = pct(sells, "routine")),
    tibble(variable = "% all sells that are opportunistic", average = pct(sells, "opportunistic")),
    stat_row("# companies / insider",      firms_per_ins$n),
    tibble(variable = "% all trades that are routine",       average = pct(tr, "routine")),
    tibble(variable = "% all trades that are opportunistic", average = pct(tr, "opportunistic"))
  )
}

# ---- Build both columns and put them side by side ----------------------------
make_cols <- function(tr, show_pct) {
  bind_rows(
    panel_a(tr)  %>% mutate(panel = "A: Firm-level"),
    panel_b(tr, show_pct) %>% mutate(panel = "B: Insider-level")
  )
}

table1 <- make_cols(universes$partitionable, show_pct = TRUE) %>%
  rename(part_avg = average, part_med = median) %>%
  left_join(
    make_cols(universes$insider, show_pct = FALSE) %>%
      rename(all_avg = average, all_med = median),
    by = c("panel", "variable")
  ) %>%
  select(panel, variable, part_avg, part_med, all_avg, all_med) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Paper's numbers for comparison (Partitionable average / Insider average):
#   Size 3,274 / 1,604; size pct 63.95 / 52.38; B/M 0.66 / 0.84;
#   # buys/company 21.10 / 31.45; # sells/company 68.89 / 59.17;
#   unique companies 5,493 / 15,276; # buys/insider 4.79 / 2.35;
#   # sells/insider 8.24 / 4.06; % buys routine 64.44; % sells routine 52.02;
#   % trades routine 54.81.
print(table1, n = Inf)

# A csv copy keeps the unrounded-looking numbers easy to compare in Excel.
write.csv(table1, table_file("99.01", "table1_summary_statistics", "csv"), row.names = FALSE)

# ---- Write Table I to Word -----------------------------------------------------
# Step 1: format the numbers the way the paper prints them
#   - Size and # of unique companies: whole numbers with commas (3,274)
#   - percentiles and % rows: two decimals with a % sign (63.95%)
#   - everything else: two decimals (21.10)
#   - empty cells (e.g. no median for % rows) stay blank
fmt_cell <- function(x, variable) {
  out <- case_when(
    is.na(x)                                        ~ "",
    variable %in% c("Size ($M)", "# of unique companies") ~ formatC(x, format = "f", digits = 0, big.mark = ","),
    grepl("percentile|^%", variable)                ~ sprintf("%.2f%%", x),
    TRUE                                            ~ sprintf("%.2f", x)
  )
  out
}

table1_fmt <- table1 %>%
  mutate(across(c(part_avg, part_med, all_avg, all_med), ~ fmt_cell(.x, variable)))

# Step 2: one flextable per panel. The extra header row groups the four number
# columns under "Partitionable Universe" and "Insider Universe", like the paper.
make_flex <- function(tbl, title) {
  tbl %>%
    select(variable, part_avg, part_med, all_avg, all_med) %>%
    flextable() %>%
    set_header_labels(variable = "", part_avg = "Average", part_med = "Median",
                      all_avg = "Average", all_med = "Median") %>%
    add_header_row(values = c("", "Partitionable Universe", "Insider Universe"),
                   colwidths = c(1, 2, 2)) %>%
    add_header_lines(title) %>%
    style_word_table(num_cols = 2:5)
}

panel_a_ft <- make_flex(filter(table1_fmt, panel == "A: Firm-level"),
                        "Panel A: Firm-Level Characteristics")
panel_b_ft <- make_flex(filter(table1_fmt, panel == "B: Insider-level"),
                        "Panel B: Insider-Level Characteristics")

panel_a_ft   # shows a preview in the RStudio Viewer
panel_b_ft

# Step 3: officer puts a heading and both panels into a new Word document.
read_docx() %>%
  body_add_par("Table I - Summary Statistics (1989-2007)", style = "heading 1") %>%
  body_add_flextable(panel_a_ft) %>%
  body_add_par("") %>%
  body_add_flextable(panel_b_ft) %>%
  print(target = table_file("99.01", "table1_summary_statistics", "docx"))

# Replication: Cohen, Malloy & Pomorski (2012), "Decoding Inside Information"

Independent R replication of **Table I** (summary statistics) and **Table II**
(returns after routine vs. opportunistic insider trades) using WRDS data.

## Setup

`.Renviron` in this folder must define (restart R after editing):

```
DATA_PATH  = "...\Data"     # raw/ and clean/ sub-folders are created here
TABLE_PATH = "...\Table"    # tables are written here

```

WRDS username and password are read from the keyring ("RStudio Keyring Secrets": "WRDS user", "WRDS pw").

## Run order

Open `Fin-961-Replication-Claude.Rproj` so the working directory is this folder,
then run the scripts in `code/` in order. Each one reads the previous step's
output from `DATA_PATH`, so you can stop and restart between them.

Every saved file starts with the number of the script that made it
(e.g. `01.04_tr_insiders_table1.parquet`, `03.01_firm_month_panel.parquet`).
The tables are written to `TABLE_PATH` as Word files:
`99.01_table1_summary_statistics.docx` and `99.02_table2_routine_opportunistic.docx`.

| Script | What it does |
|---|---|
| `00.01-Setup.R` | Packages, paths, WRDS connection helper (sourced by every script) |
| `01.01-Download-CRSP-Monthly.R` | CRSP monthly returns, names history, delisting returns |
| `01.02-Download-CCM-Link.R` | Compustat GVKEY to CRSP PERMNO links |
| `01.03-Download-Compustat-Quarterly.R` | Quarterly book equity inputs |
| `01.04-Download-Insider-Trades.R` | Thomson Reuters Form 4 open-market buys/sells (incl. amendments) |
| `02.01-Clean-CRSP-Compustat.R` | Firm-month file: returns, size, B/M, percentiles |
| `02.02-Clean-Insider-Trades.R` | Quality filters, amendments, CUSIP to PERMNO, one trade per insider-stock-day-direction |
| `02.03-Classify-Routine-Opportunistic.R` | Routine / opportunistic labels per insider-year |
| `03.01-Firm-Month-Panel.R` | Regression sample for Table II |
| `99.01-Table-1-Summary-Stats.R` | Table I |
| `99.02-Table-2-Return-Regressions.R` | Table II and the opportunistic-minus-routine F-tests |

## Targets from the paper

* Table I: 64.44% of buys, 52.02% of sells, 54.81% of all classified trades are routine.
* Table II: 48,460 firm-months; column 6: Opp. Buy 0.57, Routine Buy -0.20,
  Opp. Sell -0.67, Routine Sell 0.14.

## Main judgment calls (easy to change)

* Insider data quality: keep Thomson `cleanse` codes R and H (`02.02`, `keep_cleanse`).
* Amendments replace the original rows for the same insider, stock, date, direction.
* A "trade" = one insider, one stock, one day, one direction (lines summed).
* Classification is re-done each year from the three preceding years, across
  all firms an insider trades (`02.03`).
* Book equity from quarterly Compustat, used from the announcement date (`rdq`).
* B/M kept only if 0 < B/M <= 100.

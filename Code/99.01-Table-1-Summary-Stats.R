# Startup -----------------------------------------------------------------

# Table I of Cohen, Malloy and Pomorski (2012): summary statistics for the
# "partitionable universe" (trades by insiders we can classify as routine or
# opportunistic) next to the full "insider universe", 1989-2007.
#   Panel A: firm-level characteristics (size, B/M, their CRSP percentiles,
#            buys and sells per company)
#   Panel B: insider-level characteristics (buys and sells per insider, trade
#            size, routine / opportunistic shares)
# Nothing here changes the saved data; it only reads 02.03 and 03.01.

#Libraries
library(arrow)
library(glue)
library(fixest)        # fast fixed-effects regressions (feols)
library(officer)       # builds the Word document the tables get written into
library(flextable)     # table formatting (fonts, headers, alignment)
library(modelsummary)  # turns regression objects into publication tables
library(tidyverse)


# clear the workspace so nothing from a previous script leaks into this one
rm(list = ls())

# download global parameters
source("Code/00-Global-Parameters.R")
source("Code/00-Ryan-Functions.R")

gc()  # free memory R is no longer using



# Data - Insider trades and firm-month panel --------------------------------

# trades from 02.03 (already labeled routine / opportunistic / NA), cut to the
# paper's 1989-2007 sample. 1986-1988 are only there to give insiders the
# three years of history the classification needs.
trades <- read_parquet(glue("{data_path}/02.03_insider_trades_classified.parquet")) |>
  mutate(year_month = as.Date(year_month)) |>
  filter(year(tran_date) >= 1989, year(tran_date) <= 2007) |>
  mutate(
    # buy/sell from the sign of net shares, not net_purchase: net_purchase is
    # built from trade VALUE (shares * price), so it is NA whenever TR has no
    # price, and one NA makes sum() return NA for that whole insider/company
    buy = shares_traded_net > 0,
    # trade size as basis points of shares outstanding. shrout is in thousands,
    # so * 1000 turns it into shares; * 10000 turns a fraction into bps.
    trade_size_bps = abs(shares_traded_net) / (shrout * 1000) * 10000
  )

# firm-month panel from 03.01. The percentile columns rank each firm against
# ALL CRSP firms in that same month (percent_rank goes from 0 to 1), which is
# how the paper can say its sample is "tilted toward bigger stocks". Ranking
# has to happen before we cut down to firms with insider trades, otherwise
# we'd be ranking insider firms only against each other.
firm_monthly <- read_parquet(glue("{data_path}/03.01_master_firm_monthly.parquet")) |>
  select(permno, year_month, mkt_cap, bk_to_mkt) |>
  mutate(year_month = as.Date(year_month)) |>
  group_by(year_month) |>
  mutate(
    size_pctl = percent_rank(mkt_cap),
    bm_pctl   = percent_rank(bk_to_mkt)
  ) |>
  ungroup()

gc()


# Function - Summarise one universe ----------------------------------------

# The two columns of Table I are the same calculations run on two different
# sets of trades, so the calculations live in one function and get called
# twice. If you change a definition, both columns change together.

# number formatting helpers: fmt() for plain numbers, pct() for percentages
fmt <- \(x, digits = 2) formatC(x, format = "f", digits = digits, big.mark = ",")
pct <- \(x) paste0(formatC(100 * x, format = "f", digits = 2), "%")

summarise_universe <- function(d) {

  # Panel A ---
  # firm characteristics measured in each firm-month where the firm had at
  # least one trade in this universe, then averaged over those firm-months
  firm_months <- d |>
    distinct(permno, year_month) |>
    left_join(firm_monthly, join_by(permno, year_month))

  # one row per company: how many buys and sells it had over the whole sample
  per_company <- d |>
    group_by(permno) |>
    summarise(n_buys = sum(buy), n_sells = sum(!buy), .groups = "drop")

  panel_a <- tibble(
    Variable = c("Size", "Size percentile", "Book-to-market",
                 "Book-to-market percentile", "# buys/ company",
                 "# sells/ company", "# of unique companies"),
    Average = c(
      fmt(mean(firm_months$mkt_cap, na.rm = TRUE), 0),
      pct(mean(firm_months$size_pctl, na.rm = TRUE)),
      fmt(mean(firm_months$bk_to_mkt, na.rm = TRUE)),
      pct(mean(firm_months$bm_pctl, na.rm = TRUE)),
      fmt(mean(per_company$n_buys)),
      fmt(mean(per_company$n_sells)),
      fmt(nrow(per_company), 0)
    ),
    Median = c(
      fmt(median(firm_months$mkt_cap, na.rm = TRUE), 0),
      pct(median(firm_months$size_pctl, na.rm = TRUE)),
      fmt(median(firm_months$bk_to_mkt, na.rm = TRUE)),
      pct(median(firm_months$bm_pctl, na.rm = TRUE)),
      fmt(median(per_company$n_buys), 0),
      fmt(median(per_company$n_sells), 0),
      ""
    )
  )

  # Panel B ---
  # one row per insider. An insider who only sells gets n_buys = 0, which is
  # why the paper's median # buys/ insider can be 0.
  per_insider <- d |>
    group_by(person_id) |>
    summarise(
      n_buys      = sum(buy),
      n_sells     = sum(!buy),
      n_companies = n_distinct(permno),
      .groups = "drop"
    )

  buys  <- d |> filter(buy)
  sells <- d |> filter(!buy)

  # routine shares only exist for classified trades; in the insider universe
  # most trades are NA, so those rows are left blank there (as in the paper)
  share_routine <- \(x) if (all(is.na(x$trader_type))) NA else mean( x$trader_type == "routine", na.rm = TRUE)
  r_buys  <- share_routine(buys)
  r_sells <- share_routine(sells)
  r_all   <- share_routine(d)
  pct_or_blank <- \(x) if (is.na(x)) "" else pct(x)

  # if more than half the trades are unclassified, this is the insider
  # universe: blank the routine / opportunistic rows
  show_shares <- mean(is.na(d$trader_type)) < 0.5

  panel_b <- tibble(
    Variable = c("# buys/ insider", "Buy trade size (bps)",
                 "% all buys that are routine", "% all buys that are opportunistic",
                 "# sells/ insider", "Sell trade size (bps)",
                 "% all sells that are routine", "% all sells that are opportunistic",
                 "# companies/ insider",
                 "% all trades that are routine", "% all trades that are opportunistic"),
    Average = c(
      fmt(mean(per_insider$n_buys)),
      fmt(mean(buys$trade_size_bps, na.rm = TRUE)),
      if (show_shares) pct_or_blank(r_buys) else "",
      if (show_shares) pct_or_blank(1 - r_buys) else "",
      fmt(mean(per_insider$n_sells)),
      fmt(mean(sells$trade_size_bps, na.rm = TRUE)),
      if (show_shares) pct_or_blank(r_sells) else "",
      if (show_shares) pct_or_blank(1 - r_sells) else "",
      fmt(mean(per_insider$n_companies)),
      if (show_shares) pct_or_blank(r_all) else "",
      if (show_shares) pct_or_blank(1 - r_all) else ""
    ),
    Median = c(
      fmt(median(per_insider$n_buys), 0),
      fmt(median(buys$trade_size_bps, na.rm = TRUE)),
      "", "",
      fmt(median(per_insider$n_sells), 0),
      fmt(median(sells$trade_size_bps, na.rm = TRUE)),
      "", "",
      fmt(median(per_insider$n_companies), 0),
      "", ""
    )
  )

  list(panel_a = panel_a, panel_b = panel_b)
}


# Table I - Compute both universes -----------------------------------------

# partitionable universe: trades by insiders with a routine/opportunistic label
partitionable <- summarise_universe(trades |> filter(!is.na(trader_type)))

# insider universe: every cleaned trade in 1989-2007, classified or not
insider_universe <- summarise_universe(trades)

# put the two universes side by side. bind_cols needs unique column names,
# so the second set gets a suffix; the Word header row below hides that.
combine_panels <- \(p, u) bind_cols(
  p,
  u |> select(Average_u = Average, Median_u = Median)
)

table1_a <- combine_panels(partitionable$panel_a, insider_universe$panel_a)
table1_b <- combine_panels(partitionable$panel_b, insider_universe$panel_b)

# look at them in the console before formatting anything
print(table1_a)
print(table1_b)

# quick sanity check against the paper: it says the partitionable sample is
# about one-third of all insider trades
mean(!is.na(trades$trader_type))


# Table I - Panel B counted by Form 4 transaction -------------------------

# The panels above count one "trade" per insider-firm-day (02.02 nets all of
# an insider's same-day transactions into one row). The paper appears to
# count individual Form 4 transactions instead. Routine traders tend to file
# many small transactions, so the counting choice alone moves the routine
# share by roughly 15-20 points. This panel recomputes Panel B with the SAME
# insider labels, only the unit being counted changes.
#
# Raw 01.02 transactions, kept to CRSP firms (same firm universe as above,
# and CRSP's shrout is needed for trade size), but with no amendment removal,
# no same-day netting and no 100-share minimum.
crsp_shrout <- read_parquet(glue("{data_path}/02.01_cleaned_crsp_data_monthly.parquet")) |>
  select(permno, cusip, year_month, shrout) |>
  mutate(year_month = as.Date(year_month)) |>
  distinct()

insider_year_labels <- read_parquet(glue("{data_path}/02.03_insider_year_classification.parquet"))

transactions <- read_parquet(glue("{data_path}/01.02_insider_trading_data.parquet")) |>
  rename(person_id = personid, tran_date = trandate) |>
  mutate(
    tran_date  = as.Date(tran_date),
    trade_year = year(tran_date),
    year_month = floor_date(tran_date, "month")
  ) |>
  filter(trade_year >= 1989, trade_year <= 2007) |>
  # inner_join = keep only transactions that match a CRSP security that month
  inner_join(crsp_shrout, join_by(cusip, year_month)) |>
  left_join(insider_year_labels, join_by(person_id, trade_year)) |>
  mutate(
    buy = trancode == "P",
    trade_size_bps = shares / (shrout * 1000) * 10000
  )

# same function as above, just fed transactions instead of insider-days;
# only its Panel B is used
partitionable_tx    <- summarise_universe(transactions |> filter(!is.na(trader_type)))
insider_universe_tx <- summarise_universe(transactions)

table1_b_tx <- combine_panels(partitionable_tx$panel_b, insider_universe_tx$panel_b)
print(table1_b_tx)

rm(crsp_shrout, transactions)
gc()


# Output - Write Table I to Word -------------------------------------------

# same formatting steps as the class 99.01: flextable builds the table, an
# extra header row groups the columns, officer writes the .docx
make_flex <- \(tbl, title) tbl |>
  flextable() |>
  set_header_labels(Variable = "", Average = "Average", Median = "Median",
                    Average_u = "Average", Median_u = "Median") |>
  add_header_row(values = c("", "Partitionable Universe", "Insider Universe"),
                 colwidths = c(1, 2, 2)) |>
  add_header_lines(title) |>
  font(fontname = "Times New Roman", part = "all") |>
  fontsize(size = 11, part = "all") |>
  align(j = 2:5, align = "center", part = "all") |>
  set_table_properties(layout = "autofit")

panel_a <- make_flex(table1_a, "Panel A: Firm-Level Characteristics")
panel_b <- make_flex(table1_b, "Panel B: Insider-Level Characteristics (one trade = insider-firm-day)")
panel_b_tx <- make_flex(table1_b_tx, "Panel B (alt.): Insider-Level Characteristics (one trade = Form 4 transaction)")

panel_a
panel_b
panel_b_tx

read_docx() |>
  body_add_par("Table I - Summary Statistics", style = "heading 1") |>
  body_add_flextable(panel_a) |>
  body_add_par("") |>
  body_add_flextable(panel_b) |>
  body_add_par("") |>
  body_add_flextable(panel_b_tx) |>
  body_end_section_portrait() |>
  print(target = glue("{table_path}/99.01_table1_summary_statistics.docx"))

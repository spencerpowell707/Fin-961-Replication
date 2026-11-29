# Startup -----------------------------------------------------------------

# Classifies insiders as routine or opportunistic each year, following Cohen,
# Malloy and Pomorski (2012). An insider becomes classifiable once they have
# traded in 3 consecutive years. From then on they are ROUTINE if, at any point
# in their past history, they traded in the same calendar month 3 years in a
# row, and OPPORTUNISTIC otherwise. Both statuses stick once earned (the
# paper's year-by-year rolling version is only a robustness check, footnote
# 10). Insiders without the history are unclassified (NA). The label is then
# attached to every trade the insider makes that year.

#Libraries
library(arrow)
library(glue)
library(tidyverse)

# clear the workspace so nothing from a previous script leaks into this one
rm(list = ls())

# download global parameters
source("Code/00-Global-Parameters.R")
source("Code/00-Ryan-Functions.R")

gc()  # free memory R is no longer using


# Data - Classify insider-years --------------------------------------------

#For every insider, I need to list the years and months that they traded
#note that this read goes to the pre cleaned IT data, this preserves the history 
#of the insiders, allowing true routine traders to show through (trading in non
#CRSP and trades under 100 shares), later pulls used the filtered IT data. 
insider_months <- read_parquet(glue("{data_path}/01.02_insider_trading_data.parquet")) |>
  rename(person_id = personid, tran_date = trandate) |>
  mutate(
    trade_year = year(tran_date), 
    trade_month = month(tran_date))|>
  distinct(person_id, trade_year, trade_month) 

#For each insider year, (that is the year each specific insider traded)
#we need to look back on the 3 previous years.
insider_years <- insider_months |>
  distinct(person_id, trade_year)

#Did the insider trade in the ALL previous 3 years, if no, they cannot be 
#classified.

rolling_years <- insider_years |>
  arrange(person_id, trade_year) |>
  group_by(person_id) |>
  mutate(
    # coalesce(..., FALSE): an insider's first 3 years have no rows above them,
    # so lag() gives NA. NA would slip past case_when() below and get labeled
    # "opportunistic", so missing history is made an explicit FALSE here.
    traded_prior_3 = coalesce(
      lag(trade_year, 1) == trade_year - 1 &
        lag(trade_year, 2) == trade_year - 2 &
        lag(trade_year, 3) == trade_year - 3,
      FALSE)) |>
  ungroup()

#is there a calendar month that they traded in all 3 years, if yes Routine,
#if not, Opportunistic.
gc()

month_patterns <- insider_months |>
  arrange(person_id, trade_month, trade_year) |>
  group_by(person_id, trade_month) |>
  mutate(three_in_a_row = coalesce(
    lag(trade_year, 1) == trade_year - 1 &
      lag(trade_year, 2) == trade_year - 2, FALSE)) |>
  ungroup() |>
  filter(three_in_a_row) |>
  # pattern ending in 2006 -> routine in 2007
  distinct(person_id, class_year = trade_year + 1)

# Make both statuses "sticky" (once earned, kept). The paper classifies from
# an insider's whole past history; the rolling version that re-checks only
# the last 3 years each year is its Internet Appendix robustness test.
#
# first year each insider can be routine: the earliest year right after any
# 3-in-a-row same-month pattern. Using the earliest year (rather than joining
# on the exact year) also covers insiders who skip the year right after their
# pattern and come back later.
first_routine <- month_patterns |>
  group_by(person_id) |>
  summarise(first_routine_year = min(class_year), .groups = "drop")

classification <- rolling_years |>
  arrange(person_id, trade_year) |>
  group_by(person_id) |>
  # cummax() = running maximum down the rows. On TRUE/FALSE (stored as 1/0) it
  # stays 0 until the first TRUE, then stays 1 forever: "eligible from the
  # first year they had 3 straight prior years of trading, onward"
  mutate(eligible = cummax(traded_prior_3) == 1) |>
  ungroup() |>
  left_join(first_routine, join_by(person_id)) |>
  mutate(trader_type = case_when(
    !eligible                                                   ~ NA_character_,  # not enough history yet
    !is.na(first_routine_year) & trade_year >= first_routine_year ~ "routine",
    TRUE                                                        ~ "opportunistic"
  ))


# Data - Attach the label to every trade -----------------------------------

# Every trade an insider makes in a year gets that insider-year's label, so a
# routine trader's off-pattern trade is still a "routine trade" (as in the paper).
# left_join keeps all trades; unclassified insiders get NA.
trades_classified <- read_parquet(glue("{data_path}/02.02_insider_trades_clean.parquet")) |>
  mutate(trade_year = year(tran_date)) |>
  left_join(
    classification |> select(person_id, trade_year, trader_type),
    join_by(person_id, trade_year)
  )

# verify the join did not duplicate trades (classification is one row per
# person-year, so it should not)
check_duplicates(trades_classified, person_id, tran_date, permno)


# Check - Share of routine vs opportunistic trades -------------------------

# Paper (Table I): about 55% of classified trades routine, 45% opportunistic;
# 64% of buys and 52% of sells routine. Not trimmed to 1989-2007 yet, so
# expect some difference.
trades_classified |>
  filter(!is.na(trader_type)) |>
  count(trader_type) |>
  mutate(share = n / sum(n))

# same split for buys (net_purchase = 1) vs sells (net_purchase = 0)
trades_classified |>
  filter(!is.na(trader_type)) |>
  count(net_purchase, trader_type) |>
  group_by(net_purchase) |>
  mutate(share = n / sum(n)) |>
  ungroup()


# Output - Save classified trades ------------------------------------------

# all years kept; Table I and II scripts filter to the 1989-2007 sample period
write_parquet(trades_classified, glue("{data_path}/02.03_insider_trades_classified.parquet"))

# also save the insider-year labels on their own (one row per person-year),
# so 99.01 can label raw Form 4 transactions for the transaction-level panel
write_parquet(
  classification |> select(person_id, trade_year, trader_type),
  glue("{data_path}/02.03_insider_year_classification.parquet")
)


# Robustness - Classification from the filtered (02.02) history --------------

# Same rules as above, but the history comes from the CLEANED 02.02 trades
# (CRSP-matched, amendments removed, netted to insider-day, >= 100 shares).
# This is the version used before switching to the raw 01.02 history. It is
# kept only so 99.02 can show Table II under both classifications. The steps
# are repeated in compact form so the main code above stays as it is.
months_f <- read_parquet(glue("{data_path}/02.02_insider_trades_clean.parquet")) |>
  mutate(trade_year = year(tran_date), trade_month = month(tran_date)) |>
  distinct(person_id, trade_year, trade_month)

# eligible: traded in each of the 3 prior years at some point (sticky)
eligible_f <- months_f |>
  distinct(person_id, trade_year) |>
  arrange(person_id, trade_year) |>
  group_by(person_id) |>
  mutate(
    traded_prior_3 = coalesce(
      lag(trade_year, 1) == trade_year - 1 &
        lag(trade_year, 2) == trade_year - 2 &
        lag(trade_year, 3) == trade_year - 3,
      FALSE),
    eligible = cummax(traded_prior_3) == 1
  ) |>
  ungroup()

# first year after any 3-in-a-row same-month pattern (sticky)
first_routine_f <- months_f |>
  arrange(person_id, trade_month, trade_year) |>
  group_by(person_id, trade_month) |>
  mutate(three_in_a_row = coalesce(
    lag(trade_year, 1) == trade_year - 1 &
      lag(trade_year, 2) == trade_year - 2, FALSE)) |>
  ungroup() |>
  filter(three_in_a_row) |>
  group_by(person_id) |>
  summarise(first_routine_year = min(trade_year) + 1, .groups = "drop")

classification_f <- eligible_f |>
  left_join(first_routine_f, join_by(person_id)) |>
  mutate(trader_type = case_when(
    !eligible                                                   ~ NA_character_,
    !is.na(first_routine_year) & trade_year >= first_routine_year ~ "routine",
    TRUE                                                        ~ "opportunistic"
  )) |>
  select(person_id, trade_year, trader_type)

write_parquet(classification_f, glue("{data_path}/02.03_insider_year_classification_filtered.parquet"))

rm(months_f, eligible_f, first_routine_f, classification_f)
gc()

# Startup -----------------------------------------------------------------

# Builds the firm-month panel used for Tables I and II: one row per firm per
# month with size, book-to-market, past returns (plus profitability, leverage,
# R&D and industry, kept in case they are useful later).
#
# Timing convention for the whole script: every variable is stored in the month
# it was actually measured, with NO lag applied here. The Table I / II scripts
# line the panel up with the insider trades (controls in month t, returns in
# month t+1), so the timing is handled in one place.

#Libraries
library(slider)      # rolling-window calculations (slide_dbl)
library(arrow)
library(glue)
library(tidyverse)


# clear the workspace so nothing from a previous script leaks into this one
rm(list = ls())

# download global parameters
source("Code/00-Global-Parameters.R")
source("Code/00-Ryan-Functions.R")

gc()  # free memory R is no longer using


# Data - Bring in monthly CRSP data ----------------------------------------

# The skeleton of the panel: every firm-month with a valid market cap. Each
# block below joins one more set of variables onto this same object.
firm_monthly <- read_parquet(glue("{data_path}/02.01_cleaned_crsp_data_monthly.parquet")) |>
  # select() can rename while selecting: mkt_cap = mthcap keeps the column but
  # gives it a clearer name
  select(permno, cusip, year_month, siccd, mkt_cap = mthcap) |>
  # require positive market cap
  filter(mkt_cap > 0) |>
  # get market cap in millions
  # CRSP reports market cap in thousands; millions is the convention in tables
  mutate(mkt_cap = mkt_cap / 1000) |>
  # get FF12 and FF49 industry classifications
  # assign_FF12/49 (from 00-Ryan-Functions.R) map a SIC code to the Fama-French
  # industry groupings, the standard way to control for industry in finance
  mutate(
    industry_ff12 = as.factor(assign_FF12(siccd)),
    industry_ff49 = as.factor(assign_FF49(siccd)),
    .after = siccd
  ) |> 
  # get year_month in date format
  mutate(year_month = ymd(year_month))



# Data - Merge return control variables ------------------------------------

# controls are stored in their own month (no lag here); the table scripts
# handle the timing when they merge this panel with the insider trades

monthly_returns <- read_parquet(glue("{data_path}/02.01_cleaned_crsp_data_monthly.parquet")) |>
  select(permno, year_month, mthret) |>
  # sort and group before slide_dbl, for the same reasons as in 02.02: the
  # window follows row order, and grouping stops it spanning two firms
  arrange(permno, year_month) |>
  group_by(permno) |>
  mutate(
    # cumulative return from months t-11 to t-1 (which becomes the standard
    # t-12 to t-2 momentum window once the panel is lagged one month)
    # \(x) ... defines an anonymous function on the fly. Inside it, x is the
    # 12 monthly returns in the window; x[1:(length(x)-1)] drops the most recent
    # one, and prod(1 + x) - 1 compounds the rest. Skipping the nearest month is
    # the standard momentum convention -- it avoids the short-term reversal that
    # shows up in the immediately preceding month.
    ret_12m_2m = slide_dbl(mthret, \(x) prod(1 + x[1:(length(x)-1)]) - 1,
                           .before = 11, .after = 0, .complete = TRUE),
    .after = mthret
  ) |>
  ungroup() |>
  select(permno, year_month, ret_1m = mthret, ret_12m_2m)

check_duplicates(monthly_returns, permno, year_month)


# merge in the return controls in their own month
firm_monthly <- firm_monthly |>
  left_join(monthly_returns, join_by(permno, year_month))

rm(monthly_returns)
gc()



# (Class version computed volatility and Amihud illiquidity here from daily
# CRSP. Removed: daily CRSP was not downloaded and the paper does not use them.)


# Data - Bring in Compustat data ------------------------------------------

compustat <- read_parquet(glue("{data_path}/02.01_cleaned_compustat_data.parquet")) |> 
  # select necessary variables
  select(
    gvkey, permno, datadate, rdq, year_month_report, # firm identifiers and dates
    atq, dlcq, dlttq, ceqq, # balance sheet
    ibq, xrdq # income statement
  ) |>
  # require positive total assets
  filter(atq > 0) |>
  # construct Compustat-only variables
  # all three are scaled by total assets so they are comparable across firms of
  # very different sizes -- an unscaled dollar figure would just proxy for size.
  # coalesce(x, 0) treats a missing value as zero, which is right for R&D and
  # debt (Compustat leaves the field blank when the firm reports none) but would
  # be wrong for earnings, which is why roa is not coalesced.
  mutate(
    rd_to_assets = coalesce(xrdq, 0) / atq, # R&D to assets ratio (use 0 if no R&D reported)
    roa = ibq / atq, # return on assets
    leverage_ratio = (coalesce(dlcq, 0) + coalesce(dlttq, 0)) / atq, # leverage ratio (use 0 if no debt reported)
  ) |>
  # if multiple reports land in the same month, keep the latest fiscal quarter
  # (max datadate), then the latest report date for that quarter (max rdq)
  # filter() inside a group compares each row against its own group's max, which
  # is how this keeps one row per firm-month rather than one row overall
  group_by(permno, year_month_report) |>
  filter(datadate == max(datadate)) |>
  ungroup() |>
  group_by(permno, year_month_report, datadate) |>
  filter(rdq == max(rdq)) |>
  ungroup() |>
  # remove intermittent variables
  # keep ceqq for bk-to-mkt later
  select(-atq, -dlcq, -dlttq, -ibq, -xrdq)



# verify no duplicates at permno, year_month level
check_duplicates(compustat, permno, year_month_report)



# Data - Add Compustat variables to monthly data --------------------------

firm_monthly <- firm_monthly |> 
  # bring in Compustat data for same year_month
  # controls are at end of year_month and rdq is during month
  # so, join closest to and including report month (May reports go with May controls)
  #
  # Accounting data arrives quarterly but the panel is monthly, so a plain join
  # on year_month would leave two out of every three months empty. closest() is
  # a "rolling join": for each firm-month it takes the most recent report at or
  # before that month, carrying the last known fundamentals forward. Writing it
  # as >= (never a future report) is what prevents look-ahead bias.
  left_join(
    compustat,
    join_by(permno, closest(year_month >= year_month_report))
  ) |>
  # remove year_month_report variable (not needed after join)
  select(-year_month_report) |>
  # get book-to-market
  # book equity from Compustat over market cap from CRSP -- the classic value
  # measure, and the reason both data sets had to be linked in 02.01
  mutate(bk_to_mkt = ceqq/mkt_cap) |>
  # paper (Table I notes): B/M negative or above 100 treated as data errors.
  # <= 0 rather than < 0 so log(bk_to_mkt) below never hits log(0) = -Inf
  mutate(bk_to_mkt = if_else(bk_to_mkt <= 0 | bk_to_mkt > 100, NA, bk_to_mkt)) |>
  # drop ceqq variable
  select(-ceqq) |>
  # null fundamentals carried more than 4 months past the report date
  # the rolling join above carries data forward indefinitely, including across a
  # firm that stops filing. Blanking anything older than roughly one reporting
  # cycle keeps genuinely stale numbers out of the regressions.
  mutate(
    months_since_rdq = interval(rdq, year_month) %/% months(1),
    # across() applies the same transformation to several columns at once, so
    # the rule does not have to be written out four separate times
    across(
      c(roa, leverage_ratio, rd_to_assets, bk_to_mkt),
      ~ if_else(months_since_rdq > 4, NA, .x)
    )
  ) |>
  select(-months_since_rdq)

# Table II uses the natural logs of size and book-to-market
firm_monthly <- firm_monthly |>
  mutate(
    log_size = log(mkt_cap),
    log_bm   = log(bk_to_mkt)
  )

# Output - Save firm-month data -------------------------------------------

write_parquet(firm_monthly, glue("{data_path}/03.01_master_firm_monthly.parquet"))

# clean up RAM
rm(firm_monthly)
gc()

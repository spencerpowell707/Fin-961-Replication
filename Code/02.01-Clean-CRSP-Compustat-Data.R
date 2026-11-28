# Startup -----------------------------------------------------------------

# First cleaning script. Takes the raw files from 01.01 and does two things:
# attaches CRSP's permno to the Compustat data (so accounting and return data
# can ever be merged), and trims CRSP monthly down to the columns the project
# actually uses. Both outputs are checked for duplicates before being saved.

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



# Data - Prepare Compustat data to be monthly -----------------------------------

# Compustat identifies firms by gvkey and CRSP by permno, and neither appears in
# the other's data. The CCM link table is the bridge, but it is a *historical*
# link: a gvkey can map to different permnos over time (spinoffs, mergers), so
# each link row is only valid between linkdt and linkenddt. That is why the join
# is done on gvkey and then filtered by date, rather than joined on gvkey alone.

# read in compustat data
compustat <- read_parquet(glue("{data_path}/01.01_compustat_quarterly.parquet")) |>
  # bring in permno
  # inner_join keeps only rows that find a match on both sides, so firms with no
  # CRSP link drop out here -- intended, since they have no return data anyway
  inner_join(
    read_parquet(glue("{data_path}/01.01_ccm_link.parquet")) |>
      # standard CCM screens: linktype keeps the reliable research-grade links,
      # linkprim keeps only the primary security so a firm with several share
      # classes does not produce duplicate rows
      filter(
        linktype %in% c("LC", "LU", "LS"),
        linkprim %in% c("C", "P")
      ) |>
      # an open-ended link has a missing end date. coalesce() replaces NA with
      # the first non-missing value given, so a far-future date here keeps
      # current links from being dropped by the date filter below.
      mutate(linkenddt = coalesce(linkenddt, as.Date("2099-12-31"))) |>
      select(gvkey, permno = lpermno, linkdt, linkenddt),
    join_by(gvkey)) |>
  # keep the row only if the link was valid on the earnings announcement date
  filter(rdq >= linkdt, rdq <= linkenddt) |>
  select(-linkdt, -linkenddt) |>
  # if two announcements on same day, keep most recent fiscal quarter
  # sort by descending datadate so that most recent datadate will be kept
  arrange(permno, rdq, desc(datadate)) |>
  # distinct with keep_all TRUE will keep the first row for each distinct group
  # (this is why the arrange() above matters -- it decides which row is "first")
  distinct(permno, rdq, .keep_all = TRUE) |>
  # create year-month for report date
  # rdq is the earnings announcement date -- the day the accounting numbers
  # became public. Rounding it to a month gives the key used in 03.01 to merge
  # fundamentals into the monthly panel, and using rdq rather than datadate is
  # what keeps the merge free of look-ahead bias: a fiscal quarter ending in
  # March is not knowable until it is announced in, say, May.
  mutate(
    year_month_report = floor_date(rdq, "month"),
    .after = rdq
  ) |>
  # get variables in order
  select(gvkey, permno, datadate, rdq, year_month_report, everything())

# verify no duplicates
# check_duplicates() (from 00-Ryan-Functions.R) stops and warns if more than one
# row shares the listed keys. Run this after every merge or collapse: a silent
# duplicate here would multiply observations in every downstream script.
check_duplicates(compustat, permno, rdq)



# Output - Save Compustat data --------------------------------------------

write_parquet(compustat, glue("{data_path}/02.01_cleaned_compustat_data.parquet"))


# Data - Get CRSP monthly data --------------------------------------------

# No cleaning needed here beyond keeping the columns the project uses -- the
# universe screens were already applied when the data was pulled in 01.01. The
# comments on each column below are worth reading: CRSP variable names are terse
# and picking the wrong one (price vs. return, cap vs. shares) is a common error.

# read in crsp data
crsp_monthly <- read_parquet(glue("{data_path}/01.01_crsp_monthly.parquet")) |>
  # get the variables I need
  select(
    permno, # identifier
    cusip, # identifier
    year_month, # month of data (beginning of month but data is as of end of this month)
    siccd, # historical sic code
    mthcap, # market cap at end of month
    mthret, # return for the month
    mthvol, # trading volume that month
    mthprc, # trading price
    shrout, # shares outstanding
    vwretd # value-weighted return for the month (including dividends)
  ) |> 
  distinct()


# verify no duplicates
check_duplicates(crsp_monthly, permno, year_month)


# Output - Save CRSP monthly data --------------------------------------------

write_parquet(crsp_monthly, glue("{data_path}/02.01_cleaned_crsp_data_monthly.parquet"))


# Startup -----------------------------------------------------------------

# First script in the pipeline. Pulls the raw CRSP, Compustat, and CCM link
# data straight from WRDS and saves them as parquet files. Nothing is cleaned
# here on purpose -- this script is the one and only trip to WRDS, so the
# underlying data cannot shift between analysis runs. Run it once; every later
# script reads the saved files.

#Libraries
library(DBI)         # generic database connection interface
library(dbplyr)      # lets dplyr verbs (filter, select) be translated into SQL
library(RPostgres)   # the specific driver WRDS uses (a Postgres database)
library(arrow)       # reading/writing parquet files
library(glue)        # string interpolation: glue("{data_path}/x") inserts the
                     # value of data_path into the string
library(tidyverse)


# clears the workspace so nothing left over from a previous script is silently
# reused -- every script must run correctly from a fresh session
rm(list = ls())

# download global parameters
source("Code/00-Global-Parameters.R")
source("Code/00-Ryan-Functions.R")

# gc() = "garbage collection". Frees memory R is no longer using. These pulls
# are large, so this appears throughout the script.
gc()


# Login to WRDS -----------------------------------------------------------

#Connect to WRDS
if(exists("wrds")){
  dbDisconnect(wrds)  # because otherwise WRDS might time out
}



# askForSecret() prompts for the username and password in a popup instead of
# storing them in the script. Never type credentials directly into code that
# gets committed to git.
wrds <- dbConnect(Postgres(),
                  host="wrds-pgdata.wharton.upenn.edu",
                  port=9737,
                  user=rstudioapi::askForSecret("WRDS user"),
                  password=rstudioapi::askForSecret("WRDS pw"),
                  sslmode="require",
                  dbname="wrds")
wrds  # checking if connection exists


# # Lookup table references on WRDS --------------------------------------
# 
# # Get a list of table references in a WRDS schema
# wrds %>%
#   DBI::dbListObjects(DBI::Id(schema = "wrdsapps")) |>
#   dplyr::pull(table) |>
#   purrr::map(~slot(.x, "name"))  |>
#   dplyr::bind_rows()  |>
#   View()
# 
#
# Download CCM link table ------------------------------------------------------

# The CCM link table maps Compustat gvkey to CRSP permno over time.
# tbl() + in_schema() reference a WRDS table lazily: nothing downloads and
# no filters run until download_parquet() sends the query to WRDS's server.
# That is why the filters below are written as ordinary dplyr verbs but execute
# as SQL on WRDS -- only the filtered rows ever travel over the network.
#
# download_parquet() (from 00-Ryan-Functions.R) streams the result to disk in
# batches so a huge table never has to fit in memory at once. It also skips the
# download entirely if the file already exists, so re-running this script is
# cheap. To genuinely refresh a table, delete its parquet file first.
tbl(wrds, in_schema("crsp", "ccmxpf_lnkhist")) |>
  download_parquet(glue("{data_path}/01.01_ccm_link.parquet"))


# Data - Download quarterly Compustat data --------------------------------

# Quarterly accounting fundamentals (assets, earnings, debt, R&D). "fundq" is
# the quarterly fundamentals table; the annual equivalent is "funda".
tbl(wrds,in_schema("comp", "fundq")) |>
  # Apply standard Compustat filters
  # Compustat stores several versions of the same firm-quarter. These four
  # filters keep exactly one: industrial format, standardized (not restated)
  # data, domestic population source, and consolidated statements. Without them
  # you get duplicate rows per firm-quarter.
  filter(indfmt=="INDL", datafmt=="STD", popsrc=="D" ,consol=="C") |>
  # require gvkey
  # gvkey is Compustat's firm identifier -- without it the row cannot be linked
  # to CRSP later in 02.01
  filter(!is.na(gvkey)) |>
  # only keep data in sample collection window
  # datadate is the fiscal quarter end. between() is shorthand for
  # datadate >= start & datadate <= end
  filter(between(datadate, data_collection_start_date, data_collection_end_date)) |>
  # filter to US companies
  filter(fic == "USA") |>
  download_parquet(glue("{data_path}/01.01_compustat_quarterly.parquet"))


# clean up space locally to save RAM
gc()



# Data - Download raw CRSP monthly data -------------------------------------------

# One row per stock per month: returns, price, market cap, volume. This is the
# CRSP v2 monthly stock file ("msf" = monthly stock file). The block of filters
# below is the standard screen that reduces CRSP to ordinary US common stocks --
# without it the sample includes ADRs, REITs, closed-end funds, and share
# classes that are not comparable to a typical operating company.
tbl(wrds, in_schema("crsp", "wrds_msfv2_query")) |>
  # require permno
  filter(!is.na(permno)) |> 
  # only keep relevant dates for the sample period
  filter(between(mthcaldt,data_collection_start_date, data_collection_end_date)) |> 
  filter(
    sharetype == "NS", # keep non-special share classes
    securitytype == "EQTY", # only look at equity
    securitysubtype == "COM", # only look at common equity
    usincflg == "Y", # only look at US firms
    issuertype %in% c("ACOR", "CORP"), # only look at corporations
    primaryexch %in% c("N", "A", "Q"), # only look at NYSE, Amex, and NASDAQ stocks
    conditionaltype %in% c("RW", "NW"), # only look after issuance
    tradingstatusflg %in% c("A", "D") # only look at actively traded stocks and delisting dates
  ) |> 
  # don't keep distribution data
  # select(-...) drops columns; starts_with('dis') matches every dividend and
  # distribution column at once
  select(-starts_with('dis')) |>
  distinct() |>
  # create a year_month variable
  # floor_date() rounds a date down to the first of its month, giving every
  # observation in a month the same value. This is the key that monthly data
  # gets merged on throughout the project.
  mutate(year_month = floor_date(mthcaldt, "month")) |>
  # reorder so the identifiers come first; everything() means "all other columns"
  select(permno, mthcaldt, year_month, everything()) |>
  download_parquet(glue("{data_path}/01.01_crsp_monthly.parquet"))



# Data - Download raw CRSP daily data -------------------------------------------

# One row per stock per trading day. Same screens as the monthly pull so the two
# files describe the same universe of firms. This is by far the largest download
# in the project, which is why only the needed columns are kept.
tbl(wrds, in_schema('crsp', 'wrds_dsfv2_query')) |>
  filter(between(dlycaldt,data_collection_start_date, data_collection_end_date)) |> 
  filter(
    sharetype == "NS", # keep non-special share classes
    securitytype == "EQTY", # only look at equity
    securitysubtype == "COM", # only look at common equity
    usincflg == "Y", # only look at US firms
    issuertype %in% c("ACOR", "CORP"), # only look at corporations
    primaryexch %in% c("N", "A", "Q"), # only look at NYSE, Amex, and NASDAQ stocks
    conditionaltype %in% c("RW", "NW"), # only look after issuance
    tradingstatusflg %in% c("A", "D") # only look at actively traded stocks and delisting dates
  ) |> 
  # keep variables I need for the project, but drop the rest to save space and speed up download
  select(permno, cusip, siccd, dlycaldt, dlyret, dlycap, dlyprevcap, dlyvol, dlyprc, dlyhigh, dlylow, vwretd, shrout) |> 
  distinct() |> 
  # create a year_month variable
  mutate(year_month = floor_date(dlycaldt, "month")) |>
  select(permno, dlycaldt, year_month, everything())  |> 
  download_parquet(glue("{data_path}/01.01_crsp_daily.parquet"))



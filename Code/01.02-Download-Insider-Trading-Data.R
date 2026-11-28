# Startup -----------------------------------------------------------------

# Downloads the raw insider trading data from WRDS (LSEG/Thomson Reuters Form 4
# filings), along with the amendment file and the holdings records needed to
# compute how many shares each insider owns. Also starts the sample selection
# table that tracks how many observations each screen removes -- that table
# becomes the "sample construction" exhibit in the paper.

#Libraries
library(DBI)         # generic database connection interface
library(dbplyr)      # translates dplyr verbs into SQL run on WRDS
library(RPostgres)   # the driver WRDS uses (a Postgres database)
library(arrow)       # reading/writing parquet files
library(glue)        # string interpolation for building file paths
library(tidyverse)


# clear the workspace so nothing from a previous script leaks into this one
rm(list = ls())

# download global parameters
source("Code/00-Global-Parameters.R")
source("Code/00-Ryan-Functions.R")

gc()  # free memory R is no longer using


# Login to WRDS -----------------------------------------------------------


#Connect to WRDS
if(exists("wrds")){
  dbDisconnect(wrds)  # because otherwise WRDS might time out
}



wrds <- dbConnect(Postgres(),
                  host="wrds-pgdata.wharton.upenn.edu",
                  port=9737,
                  user=rstudioapi::askForSecret("WRDS user"),
                  password=rstudioapi::askForSecret("WRDS pw"),
                  sslmode="require",
                  dbname="wrds")
wrds  # checking if connection exists


# Data - Set up an observation filtering table ----------------------------

# Empty table that sample_filtering_tracker() writes into as the pipeline runs.
# Each call adds one row: the screen applied and how many observations survive.
# Creating it empty here means the counts always start fresh for a clean run.
sample_selection <- tibble(
  description = character(),
  observations = integer(),
  script = character()
)


# Data - Download amendment file ------------------------------------------

# get a list of amended DCNs to remove
# A DCN is the filing identifier LSEG assigns to each Form 4. When an insider
# corrects a filing, the amendment gets its own DCN and points back at the
# original, so this table is what lets 03.02 tell the two apart.
tbl(wrds, in_schema("tr_insiders", "amend")) |>
  download_parquet(glue("{data_path}/01.02_form4_amendment_data.parquet"))


# Data - Download insider trading data --------------------------------

# # Get a list of table references in a WRDS schema
# wrds |> 
#   DBI::dbListObjects(DBI::Id(schema = "tr_insiders")) |>
#   dplyr::pull(table) |>
#   purrr::map(~slot(.x, "name"))  |>
#   dplyr::bind_rows()  |>
#   View()


# "table1" is Table I of the Form 4: transactions in non-derivative securities,
# i.e. ordinary purchases and sales of the company's stock. (Table II, in a
# separate WRDS table, covers options and other derivatives.)
#
# Each sample_filtering_tracker() call below records how many rows remain at
# that point and then passes the data through unchanged, so it can sit in the
# middle of a pipe without breaking it. Reading the tracker calls top to bottom
# gives the sample construction table.
insider_trading_data <- tbl(wrds, in_schema("tr_insiders", "table1")) |>
  # only get trades for dates I need
  filter(between(trandate, data_collection_start_date, data_collection_end_date)) |>
  # record sample size
  sample_filtering_tracker("sample_selection", "January 1986 - December 2007", "01.02-Download-Insider-Trading-Data.R") |>
  # cleanse records with incomplete data as recommended by WRDS
  # https://wrds-www.wharton.upenn.edu/pages/support/support-articles/thomson-reuters/insiders/code-flags-cleanses-and-cleanse/
  filter(cleanse %in% c("S", "A") == F) |> 
  # record sample size
  sample_filtering_tracker("sample_selection", "Remove Cleanse Code S & A", "01.02-Download-Insider-Trading-Data.R") |> 
  # only look at purchases and sales
  # trancode "P" = open-market purchase, "S" = open-market sale. Everything
  # else (option exercises, grants, gifts, dispositions to the issuer) is not a
  # voluntary trading decision, so it says nothing about what the insider knows.
  filter(trancode %in% c("P", "S")) |>
  # record sample size
  sample_filtering_tracker("sample_selection", "Purchases & Sales Only", "01.02-Download-Insider-Trading-Data.R") |> 
  # merge in 10b5-1 plan flag
  # Rule 10b5-1 plans are pre-scheduled trades. They are a standard control in
  # this literature because they are set up in advance, so they are much less
  # likely to reflect information the insider holds at the trade date.
  # left_join keeps every row on the left and attaches matches from the right;
  # rows with no match get NA in the new columns.
  left_join(
    tbl(wrds, in_schema("tr_insiders", "rule10b5")) |> 
      filter(
        table_type == "1", # in table 1
        flag == "Y" # 10b5-1 plan flag
      ) |> 
      select(dcn, seqnum) |> 
      mutate(rule10b5_trade = 1L), # create a flag for 10b5-1 trades
    join_by(dcn, seqnum)
  ) |> 
  # joining the table means that any non-10b5-1 trade is marked as NA
  # coalesce turns those NA's to 0
  mutate(rule10b5_trade = coalesce(rule10b5_trade, 0L)) |>
  # create 8-digit cusip for merging
  # the insider data stores the CUSIP in two pieces; CRSP stores 8 digits, so
  # pasting them back together is what makes the merge in 03.02 possible.
  # .after = cusip2 just controls where the new column is placed.
  mutate(cusip = paste0(cusip6, cusip2), .after = cusip2) |>
  download_parquet(glue("{data_path}/01.02_insider_trading_data.parquet"))

#Not needed for this replication project
# Data - Download holdings records for total shares held ------------------

# total shares held must be computed from ALL Table 1 records in a filing —
# option exercises, awards, etc. also carry sharesheld, and the max-seqnum
# direct record in a DCN may be a non-P/S transaction
#  tbl(wrds, in_schema("tr_insiders", "table1")) |>
 #   filter(between(secdate, data_collection_start_date, data_collection_end_date)) |>
# same record-quality screen as the trade pull
#  filter(cleanse %in% c("S", "A") == F) |>
#  select(personid, dcn, seqnum, ownership, sharesheld) |>
# download_parquet(glue("{data_path}/01.02_form4_holdings_data.parquet"))


# Output - Save sample selection table ------------------------------------

# saved as CSV rather than parquet because 03.02 reads it back in and appends
# to it, and because it is small enough to open and eyeball in Excel
write_csv(sample_selection, glue("{table_path}/01.02_insider_trading_sample_selection_base.csv"))


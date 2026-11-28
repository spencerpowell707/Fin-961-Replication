# Startup -----------------------------------------------------------------

# Cleans the raw Form 4 trades from 01.02 into one row per insider-firm-trade
# date and matches each trade to its CRSP security (permno) using monthly CRSP.
# Adapted from the class 03.02 script, keeping only the trade-level data set.
# The sample is NOT trimmed to 1989-2007 here: the routine/opportunistic
# classification in 02.03 needs each insider's trades in the three prior years.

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


# Data - Set up the observation filtering table ----------------------------

# Only keeping the trade date, not the filing date for this replication
sample_selection_trade <- read_csv(glue("{table_path}/01.02_insider_trading_sample_selection_base.csv"))


# Data - Download insider trading data ------------------------------------

# Roles are stored in up to four columns (rolecode1-4) because one person can
# hold several titles -- a CEO who also chairs the board. Each block below asks
# "does ANY of the four columns contain this role?" and stores the answer as a
# 0/1 indicator. The pieces:
#   rolecode1 == "CEO"     TRUE/FALSE/NA for each row
#   coalesce(..., FALSE)   turns the NAs (unfilled role slots) into FALSE, so
#                          they do not poison the comparison
#   |                      OR across the four slots
#   as.integer()           converts TRUE/FALSE into 1/0 for use in regressions
it_data_raw <- read_parquet(glue("{data_path}/01.02_insider_trading_data.parquet")) |>
  # create position indicators variables
  mutate(
    ceo = as.integer(
      coalesce(rolecode1 == "CEO", FALSE) |
        coalesce(rolecode2 == "CEO", FALSE) |
        coalesce(rolecode3 == "CEO", FALSE) |
        coalesce(rolecode4 == "CEO", FALSE)
    ),
    cfo = as.integer(
      coalesce(rolecode1 == "CFO", FALSE) |
        coalesce(rolecode2 == "CFO", FALSE) |
        coalesce(rolecode3 == "CFO", FALSE) |
        coalesce(rolecode4 == "CFO", FALSE)
    ),
    board_chair = as.integer(
      coalesce(rolecode1 == "CB", FALSE) |
        coalesce(rolecode2 == "CB", FALSE) |
        coalesce(rolecode3 == "CB", FALSE) |
        coalesce(rolecode4 == "CB", FALSE)
    ),
    manager = as.integer(
      coalesce(rolecode1 %in% c("AV","CI","CO","CT","EVP","O","OB","OP","OS","OT","OX","P","S","SVP","VP"), FALSE) |
        coalesce(rolecode2 %in% c("AV","CI","CO","CT","EVP","O","OB","OP","OS","OT","OX","P","S","SVP","VP"), FALSE) |
        coalesce(rolecode3 %in% c("AV","CI","CO","CT","EVP","O","OB","OP","OS","OT","OX","P","S","SVP","VP"), FALSE) |
        coalesce(rolecode4 %in% c("AV","CI","CO","CT","EVP","O","OB","OP","OS","OT","OX","P","S","SVP","VP"), FALSE)
    ),
    director = as.integer(
      coalesce(rolecode1 %in% c("D","DO","H","OD","VC"), FALSE) |
        coalesce(rolecode2 %in% c("D","DO","H","OD","VC"), FALSE) |
        coalesce(rolecode3 %in% c("D","DO","H","OD","VC"), FALSE) |
        coalesce(rolecode4 %in% c("D","DO","H","OD","VC"), FALSE)
    )
  ) |> 
  # get indicator if the CEO is also the board chair
  mutate(ceo_duality = if_else(ceo == 1 & board_chair == 1, 1, 0)) |>
  # make the position unique to the trade date and keep indicator by order of importance (CEO, CFO, board chair, manager, director)
  #
  # Two things happen here. First, max() within the group makes the role sticky
  # across every filing row for that person-firm-day, so a title recorded on one
  # row applies to all of them. Second, the cascade of if_else() statements
  # enforces a hierarchy: once someone is flagged CEO, the lower categories are
  # forced to 0. Without it a CEO would count as CEO *and* manager, the
  # indicators would sum to more than one, and the regression coefficients could
  # not be read as "relative to everyone else".
  group_by(personid, cusip, trandate) |>
  mutate(
    ceo_duality = max(ceo_duality, na.rm = T),
    ceo = max(ceo, na.rm = T),
    cfo = if_else(ceo == 1, 0, max(cfo, na.rm = T)),
    board_chair = if_else(ceo == 1 | cfo == 1, 0, max(board_chair, na.rm = T)),
    manager = if_else(ceo == 1 | cfo == 1 | board_chair == 1, 0, max(manager, na.rm = T)),
    director = if_else(ceo == 1 | cfo == 1 | board_chair == 1 | manager == 1, 0, max(director, na.rm = T))
  ) |> 
  ungroup() |>
  # get a purchase indicator
  mutate(purchase = as.integer(trancode == "P")) |> 
  # keep the variables I need to get data at trade date level
  select(
    person_id = personid, cusip, dcn, # identifiers
    tran_date = trandate, sec_date = secdate, # dates
    purchase, shares, tprice, rule10b5_trade, # trade characteristics
    director, manager, ceo, cfo, board_chair, ceo_duality # insider characteristics
  )

# Data - Bring in CRSP monthly data for matching ----------------------------

# The class version matched on the exact trade DATE using daily CRSP. This
# replication only downloaded monthly CRSP, so trades are matched on the
# trade MONTH instead: floor_date() turns 1995-03-17 into 1995-03-01, the same
# value CRSP's year_month uses. cusip in CRSP v2 is the historical CUSIP, which
# is what the insider data records at the time of the trade.
crsp_monthly <- read_parquet(glue("{data_path}/02.01_cleaned_crsp_data_monthly.parquet")) |>
  select(
    permno, # security identifier
    cusip, # historical 8-digit CUSIP, the match key
    year_month, # month of the observation
    shrout # shares outstanding (thousands), for trade size in Table I
  ) |>
  mutate(year_month = as.Date(year_month)) |>
  distinct()


# Data - Match trades to CRSP ------------------------------------------------

it_data_raw <- it_data_raw |>
  # month of the trade, the monthly match key
  mutate(year_month = floor_date(tran_date, "month")) |>
  left_join(crsp_monthly, join_by(cusip, year_month)) |>
  # no permno means the trade could not be matched to a CRSP security, so there
  # is no return data for it and it cannot be used
  drop_na(permno) |>
  # record sample size
  sample_filtering_tracker("sample_selection_trade", "CRSP Data Available", "02.02-Clean-Insider-Trades.R")

# Note: the class version also dropped trades priced outside the day's high-low
# range (a sign of a private transaction). That needs daily prices, which the
# monthly CRSP v2 file does not have (no askhi/bidlo columns), and the paper does
# not describe this, so it is left out here.

rm(crsp_monthly)
gc()


# Data - Create trade-date level data set ---------------------------------

# Collapses the raw records down to one row per insider-firm-trade date. An
# insider often splits a position across several fills in a day; those are one
# economic decision, so they are netted together here.
#
# Note the pattern used to collapse: group_by() then mutate() writes the group
# total onto every row, and distinct() afterwards keeps one. That is equivalent
# to summarise() but keeps the other columns without having to list them all.
it_data_trade <- it_data_raw |>
  # remove original trade if amended
  # want the actual trade value, not announcement level
  left_join(
    read_parquet(glue("{data_path}/01.02_form4_amendment_data.parquet")) |> 
      select(dcn) |> 
      distinct() |> 
      mutate(amended_trade = 1),
    join_by(dcn)
  ) |> 
  # is.na() is required as well as == 0: the join above only marks amended
  # filings, so everything else is NA rather than 0, and a bare == comparison
  # against NA returns NA (not TRUE), which filter() drops.
  filter(amended_trade == 0 | is.na(amended_trade)) |>
  # record sample size
  sample_filtering_tracker("sample_selection_trade", "Remove original of amended trades", "02.02-Clean-Insider-Trades.R") |>
  # get a variable equal to 1 for purchase and -1 for sale
  # multiplying shares by this sign is what makes the sums below "net" rather
  # than "total" -- a 100-share buy and a 100-share sale cancel to zero
  mutate(purchase_sale = if_else(purchase == 1, 1, -1)) |>
  # group by person, firm, trade date
  group_by(person_id, permno, cusip, tran_date) |> 
  # get net shares traded, net trade value, and net purchase indicator for the trade date
  mutate(
    rule10b5_trade_day = as.integer(sum(rule10b5_trade, na.rm = T) > 0), # flag if any of the trades on the trade date are part of a 10b5-1 plan
    shares_traded_total = sum(shares), # total shares traded by the insider-firm on the trade date
    shares_traded_net = sum(purchase_sale * shares), # net shares traded
    trade_value_net = sum(purchase_sale * shares * tprice), # net value of trade
    net_purchase = if_else(trade_value_net > 0, 1, 0) # net purchase indicator
  ) |> 
  ungroup() |> 
  # keep the variables I need at trade date level
  select(
    permno, cusip, person_id, # identifiers
    tran_date, year_month, # date variables
    shrout, # shares outstanding (thousands) in the trade month
    shares_traded_total, shares_traded_net, trade_value_net, net_purchase, rule10b5_trade_day, # trade characteristics
    director, manager, ceo, cfo, board_chair, ceo_duality # insider characteristics
  ) |> 
  distinct() |> 
  # record sample size
  sample_filtering_tracker("sample_selection_trade", "Aggregate to Insider-Firm-Trade Day", "02.02-Clean-Insider-Trades.R") |>
  # require at least 100 shares to be traded (Akbas, Jiang, & Koch, 2020 and others)
  filter(abs(shares_traded_net) >= 100) |> 
  # record sample size
  sample_filtering_tracker("sample_selection_trade", "Net shares traded >= 100", "02.02-Clean-Insider-Trades.R")

# Note: the class version also required shares traded <= that DAY's volume.
# That again needs daily CRSP, and the paper does not use it, so it is dropped.

# verify no duplicates at insider-firm-trade date level
check_duplicates(it_data_trade, person_id, tran_date, permno)


# Output - Save the trade-level data set and the sample filtering table -----

write_parquet(it_data_trade, glue("{data_path}/02.02_insider_trades_clean.parquet"))

write_csv(sample_selection_trade, glue("{table_path}/02.02_insider_trading_sample_selection.csv"))

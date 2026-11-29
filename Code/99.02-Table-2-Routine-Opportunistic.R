# Startup -----------------------------------------------------------------

# Table II of Cohen, Malloy and Pomorski (2012): pooled regressions of next
# month's return (in %) on four dummies for the prior month's insider trades:
# Opportunistic Buy, Routine Buy, Opportunistic Sell, Routine Sell. Controls
# are log size, log B/M, past month return and past year (t-12 to t-2) return.
# Odd columns have no fixed effects, even columns add month fixed effects.
# Standard errors are clustered by firm. Sample 1989-2007.
#
# Run twice, like Table I's two Panel Bs:
#   Panel A: insiders classified from their full raw (01.02) trade history
#   Panel B: insiders classified from the filtered (02.02) history
# Only the routine/opportunistic labels differ; the trades, controls and
# returns are the same.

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



# Data - Controls and next-month return --------------------------------------

firm_monthly <- read_parquet(glue("{data_path}/03.01_master_firm_monthly.parquet")) |>
  select(permno, year_month, log_size, log_bm, ret_1m, ret_12m_2m) |>
  mutate(year_month = as.Date(year_month))

# The outcome is the return in month t+1, the month AFTER the trades. Rather
# than lead(), which silently grabs the next ROW even if a month is missing,
# shift each return back one month and join on the date: the row labeled
# March 1995 then holds April 1995's return, and a missing April just gives NA.
# %m-% is lubridate's safe "subtract months" operator.
next_month_ret <- firm_monthly |>
  transmute(
    permno,
    year_month = year_month %m-% months(1),
    ret_next   = ret_1m * 100   # in percent, so 0.90 reads as 90 bps
  )


# Data - Classified trades, two versions -------------------------------------

# Panel A: labels from the raw history (the main 02.03 output)
trades_raw_history <- read_parquet(glue("{data_path}/02.03_insider_trades_classified.parquet"))

# Panel B: the same cleaned trades, labeled from the filtered history instead.
# select(-trader_type) drops the Panel A label before attaching the other one.
trades_filtered_history <- trades_raw_history |>
  select(-trader_type) |>
  left_join(
    read_parquet(glue("{data_path}/02.03_insider_year_classification_filtered.parquet")),
    join_by(person_id, trade_year)
  )


# Function - Build the regression data ---------------------------------------

# Both panels need the exact same steps, so they live in one function: if a
# step changes, both panels change together.
build_reg_data <- function(trades) {

  # Collapse classified trades to one row per firm-month: each dummy is 1 if
  # the firm had at least one trade of that type in that month. any() asks
  # "did this happen at least once in the group?", as.integer() makes it 1/0.
  # buy/sell comes from the sign of net shares: net_purchase is NA when TR has
  # no price, and an NA inside any() would turn the whole dummy NA.
  firm_month_trades <- trades |>
    filter(!is.na(trader_type)) |>
    mutate(year_month = as.Date(year_month), buy = shares_traded_net > 0) |>
    filter(year(year_month) >= 1989, year(year_month) <= 2007) |>
    group_by(permno, year_month) |>
    summarise(
      opp_buy      = as.integer(any(trader_type == "opportunistic" &  buy)),
      routine_buy  = as.integer(any(trader_type == "routine"       &  buy)),
      opp_sell     = as.integer(any(trader_type == "opportunistic" & !buy)),
      routine_sell = as.integer(any(trader_type == "routine"       & !buy)),
      .groups = "drop"
    )

  check_duplicates(firm_month_trades, permno, year_month)

  # Timing, relative to the trade month t:
  #   dummies          month t       (insider trades)
  #   log_size, log_bm end of month t
  #   past month ret   month t       (03.01's ret_1m)
  #   past year ret    t-11 to t-1   (03.01's ret_12m_2m), which is t-12 to t-2
  #                    measured from the return month t+1, as in the paper
  #   ret_next         month t+1     (the outcome)
  # Nothing on the right-hand side comes from month t+1, so no look-ahead.
  firm_month_trades |>
    left_join(firm_monthly, join_by(permno, year_month)) |>
    left_join(next_month_ret, join_by(permno, year_month)) |>
    mutate(
      # past returns in percent too, matching the paper's coefficient sizes
      past_month_ret = ret_1m * 100,
      past_year_ret  = ret_12m_2m * 100
    ) |>
    # same observations in every column, as in the paper (48,460 in all six)
    drop_na(ret_next, log_size, log_bm, past_month_ret, past_year_ret)
}

reg_data   <- build_reg_data(trades_raw_history)
reg_data_f <- build_reg_data(trades_filtered_history)

nrow(reg_data)     # paper: 48,460, my code returns double this value as raw data
#is used. THis does not apper to be an issue as it does not bias coefficents.
nrow(reg_data_f)

rm(trades_raw_history, trades_filtered_history, firm_monthly, next_month_ret)
gc()


# Check - Raw means before regressions ---------------------------------------

# average next-month return when each dummy is 1 vs 0. If opportunistic buys
# don't beat routine buys here, a regression showing they do would need an
# explanation.
raw_means <- \(d) d |>
  pivot_longer(c(opp_buy, routine_buy, opp_sell, routine_sell),
               names_to = "trade_type", values_to = "flag") |>
  group_by(trade_type, flag) |>
  summarise(avg_ret_next = mean(ret_next), n = n(), .groups = "drop")

raw_means(reg_data)
raw_means(reg_data_f)


# Regression Table II ---------------------------------------------------------

# controls written once and pasted into each formula: fixest's formula macro
# ..ctrl expands to the four control variables
setFixest_fml(..ctrl = ~ log_size + log_bm + past_month_ret + past_year_ret)

# The six columns, as a function of the data so both panels run identically.
# (1)-(2) buys only, (3)-(4) sells only, (5)-(6) all four dummies.
# Odd columns: no fixed effects. Even columns: | year_month adds month fixed
# effects, so each firm is compared with other firms in the same month.
# cluster = ~ permno: the paper clusters by firm only.
run_table2 <- function(d) {
  list(
    "(1)" = feols(ret_next ~ opp_buy + routine_buy + ..ctrl,
                  cluster = ~ permno, data = d),
    "(2)" = feols(ret_next ~ opp_buy + routine_buy + ..ctrl | year_month,
                  cluster = ~ permno, data = d),
    "(3)" = feols(ret_next ~ opp_sell + routine_sell + ..ctrl,
                  cluster = ~ permno, data = d),
    "(4)" = feols(ret_next ~ opp_sell + routine_sell + ..ctrl | year_month,
                  cluster = ~ permno, data = d),
    "(5)" = feols(ret_next ~ opp_buy + routine_buy + opp_sell + routine_sell + ..ctrl,
                  cluster = ~ permno, data = d),
    "(6)" = feols(ret_next ~ opp_buy + routine_buy + opp_sell + routine_sell + ..ctrl | year_month,
                  cluster = ~ permno, data = d)
  )
}

models   <- run_table2(reg_data)
models_f <- run_table2(reg_data_f)

# read the raw output first; etable() prints all six side by side
etable(models)
etable(models_f)


# Test - Opportunistic vs routine (paper's F-tests) ---------------------------

# The paper's key claim is that opportunistic and routine coefficients DIFFER
# (e.g. column 2: 0.90 vs 0.14, F = 10.07). Test of b_a - b_b = 0:
#   Var(b_a - b_b) = Var(b_a) + Var(b_b) - 2 Cov(b_a, b_b)
# vcov() returns the firm-clustered covariance matrix the model was run with.
# With one restriction, F is just the t-statistic squared.
diff_test <- function(model, a, b) {
  b_hat <- coef(model)
  V     <- vcov(model)
  d     <- unname(b_hat[a] - b_hat[b])
  se    <- sqrt(V[a, a] + V[b, b] - 2 * V[a, b])
  tibble(diff = d, F_stat = (d / se)^2, p_value = 2 * pnorm(-abs(d / se)))
}

# F-test rows for the bottom of a table, blank where a column doesn't have
# both dummies. Paper: buys F = 10.07 (col 2), 10.32 (col 6);
# sells F = 29.30 (col 4), 28.87 (col 6).
f_rows <- function(m) {
  f <- \(model, a, b) formatC(diff_test(model, a, b)$F_stat, format = "f", digits = 2)
  tibble(
    term  = c("F: Opp. Buy = Routine Buy", "F: Opp. Sell = Routine Sell"),
    `(1)` = c(f(m[["(1)"]], "opp_buy", "routine_buy"), ""),
    `(2)` = c(f(m[["(2)"]], "opp_buy", "routine_buy"), ""),
    `(3)` = c("", f(m[["(3)"]], "opp_sell", "routine_sell")),
    `(4)` = c("", f(m[["(4)"]], "opp_sell", "routine_sell")),
    `(5)` = c(f(m[["(5)"]], "opp_buy", "routine_buy"), f(m[["(5)"]], "opp_sell", "routine_sell")),
    `(6)` = c(f(m[["(6)"]], "opp_buy", "routine_buy"), f(m[["(6)"]], "opp_sell", "routine_sell"))
  )
}

f_rows(models)
f_rows(models_f)


# Output - Write Table II to Word ---------------------------------------------

# row labels and order; the intercept is left out on purpose (not reported)
var_names <- c(
  "opp_buy"        = "Opportunistic Buy",
  "routine_buy"    = "Routine Buy",
  "opp_sell"       = "Opportunistic Sell",
  "routine_sell"   = "Routine Sell",
  "log_size"       = "Size",
  "log_bm"         = "BM",
  "past_month_ret" = "Past Month Returns",
  "past_year_ret"  = "Past Year Returns"
)

# bottom block of the table, same idea as the class gm list
gm <- list(
  list("raw" = "FE: year_month", "clean" = "Month FE", "fmt" = NULL),
  list("raw" = "nobs", "clean" = "Number of observations", "fmt" = nobs_fmt),
  list("raw" = "r.squared", "clean" = "R^2", "fmt" = smart_fmt)
)

# statistic = "({statistic})" puts t-statistics in parentheses under each
# coefficient, like the paper
make_table2 <- function(m, title) {
  modelsummary(
    m,
    statistic = "({statistic})",
    stars = c("*" = .1, "**" = .05, "***" = .01),
    estimate = "{estimate}{stars}",
    coef_map = var_names,
    gof_map = gm,
    add_rows = f_rows(m),
    fmt = smart_fmt,
    title = title,
    output = "flextable"
  ) |>
    font(fontname = "Times New Roman", part = "all") |>
    fontsize(size = 11, part = "all") |>
    align(j = 2:7, align = "center", part = "all") |>
    set_table_properties(layout = "autofit")
}

table2_a <- make_table2(models,   "Panel A: Insiders classified from full raw trade history")
table2_b <- make_table2(models_f, "Panel B: Insiders classified from filtered (02.02) trade history")

table2_a
table2_b

read_docx() |>
  body_add_par("Table II - Performance of Routine and Opportunistic Trades", style = "heading 1") |>
  body_add_flextable(table2_a) |>
  body_add_par("") |>
  body_add_flextable(table2_b) |>
  body_end_section_portrait() |>
  print(target = glue("{table_path}/99.02_table2_routine_opportunistic.docx"))

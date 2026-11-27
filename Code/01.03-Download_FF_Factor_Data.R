# Startup -----------------------------------------------------------------

# Downloads the Fama-French asset pricing factors from Ken French's data library
# and saves them in daily and monthly files. The daily factors feed the rolling
# alpha estimated in 02.02; the monthly factors are there for portfolio sorts.
#
# These come from a website rather than WRDS, so the pattern is different from
# 01.01: download a zip, unzip it, read the CSV inside, clean up the header rows.

#Libraries
library(arrow)
library(glue)
library(tidyverse)


# clear the workspace so nothing from a previous script leaks into this one
rm(list = ls())

# download global parameters
source('Code/00-Global-Parameters.R')
source('Code/00-Ryan-Functions.R')

gc()  # free memory R is no longer using



# Data - Download daily Fama-French factors from Ken French's website ----------------------------------

# Download the Fama-French factors from Ken French's website
# The daily FF3 file: market excess return (mkt_rf), size (smb), value (hml),
# and the risk-free rate (rf).
ff_url <- "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/ftp/F-F_Research_Data_Factors_daily_CSV.zip"

# Create temp files for download and extraction.
# Use a unique extraction dir (not the shared tempdir()) so that files left
# behind by other downloads in this session can't be matched by list.files().
temp_zip <- tempfile(fileext = ".zip")
temp_dir <- tempfile()
dir.create(temp_dir)

download.file(ff_url, temp_zip, mode = "wb")

# Extract to temp directory
unzip(temp_zip, exdir = temp_dir)

# Find the CSV file (handles any naming variation)
csv_file <- list.files(temp_dir, pattern = "F-F_Research_Data_Factors.*\\.CSV$", 
                       full.names = TRUE, ignore.case = TRUE)

# Read the CSV, skipping the header rows.
# -99.99 / -999 are Ken French's missing-value codes; treat them as NA.
# skip = 5 drops Ken French's copyright/description block at the top of the
# file; col_names then supplies our own names. Everything is read as text on
# purpose -- the file mixes dates and stray footer rows, so it is converted to
# numbers below only after the junk rows are removed.
ff_factors <- read_csv(
  csv_file[1],
  skip = 5,
  col_names = c("date", "mkt_rf", "smb", "hml", "rf"),
  col_types = cols(.default = col_character()),
  na = c("", "NA", "-99.99", "-999")
)

# Unlink the zip file so I can get momentum factor
unlink(temp_zip)


# Create an FF factors data set
ff_factors <- ff_factors |>
  # Remove annual data (rows where date has only 4 characters are annual)
  # Ken French appends an annual-frequency block to the bottom of the same file,
  # dated YYYY. Keeping only 8-character YYYYMMDD dates drops that block along
  # with any stray footer text.
  filter(str_length(str_trim(date)) == 8) |>
  # Parse date and get returns into percentage points
  mutate(
    across(c(mkt_rf, smb, hml, rf), as.numeric),
    date = ymd(date), # convert to date
    across(where(is.numeric), \(x) x / 100) # convert from percent to decimal returns
  )


# Download the momentum factor from Ken French's website
mom_url <- "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/ftp/F-F_Momentum_Factor_daily_CSV.zip"

# Create temp files for download and extraction.
# Use a unique extraction dir (not the shared tempdir()) so that files left
# behind by other downloads in this session can't be matched by list.files().
temp_zip <- tempfile(fileext = ".zip")
temp_dir <- tempfile()
dir.create(temp_dir)

download.file(mom_url, temp_zip, mode = "wb")

# Extract to temp directory
unzip(temp_zip, exdir = temp_dir)

# Find the CSV file (handles any naming variation)
csv_file <- list.files(temp_dir, pattern = "F-F_Momentum_Factor.*\\.CSV$", 
                       full.names = TRUE, ignore.case = TRUE)

# Read the CSV, skipping the header rows.
# -99.99 / -999 are Ken French's missing-value codes; treat them as NA.
mom_data <- read_csv(
  csv_file[1],
  skip = 14,
  col_names = c("date", "mom"),
  col_types = cols(.default = col_character()),
  na = c("", "NA", "-99.99", "-999")
)


# Process the data
mom_factor <- mom_data |>
  # Remove annual data (rows where date has only 4 characters are annual)
  filter(str_length(str_trim(date)) == 8) |>
  # Parse date and get returns into percentage points
  mutate(
    across(c(mom), as.numeric),
    date = ymd(date), # convert to date
    across(where(is.numeric), \(x) x / 100) # convert from percent to decimal returns
  )


# merge in the momentum factor with the FF3 factors
ff_factors <- ff_factors |> 
  left_join(mom_factor, join_by(date))


# clean up
rm(mom_data, mom_factor, csv_file, temp_zip, temp_dir)
gc()



# Output - Save daily factors ---------------------------------------------

write_parquet(ff_factors, glue("{data_path}/01.03_ff_factors_daily.parquet"))

# Data - Download monthly Fama-French factors from Ken French's website -----------

# Three monthly files are needed (FF3, momentum, FF5), and the download-unzip-
# read steps are identical for each. Rather than copy the block above three more
# times, the two helper functions below do it once and get called three times.
# Writing a function the moment you would otherwise copy-paste is the habit
# worth taking away from this section.

# helper: download a Ken French CSV zip and return the path to the extracted CSV
download_ff_csv <- function(url, csv_pattern) {
  temp_zip <- tempfile(fileext = ".zip")
  # unique extraction dir so leftover files from other downloads in this
  # session can't be matched by list.files() below
  temp_dir <- tempfile()
  dir.create(temp_dir)
  download.file(url, temp_zip, mode = "wb")
  unzip(temp_zip, exdir = temp_dir)
  csv_file <- list.files(
    temp_dir, pattern = csv_pattern,
    full.names = TRUE, ignore.case = TRUE
  )
  unlink(temp_zip)
  csv_file[1]
}


# helper: read a Ken French monthly factor CSV. The YYYYMM filter strips
# the header rows and the annual-frequency block at the end of each file.
read_ff_csv <- function(csv_path, factor_names, skip = 3) {
  read_csv(
    csv_path,
    skip = skip,
    col_names = c("date", factor_names),
    col_types = cols(date = col_character(), .default = col_double()),
    # -99.99 / -999 are Ken French's missing-value codes; treat them as NA
    na = c("", "NA", "-99.99", "-999")
  ) |>
    filter(!is.na(date), str_detect(date, "^\\d{6}$")) |>
    mutate(
      date = ym(date),
      # CSV values are in percent; divide by 100 for decimal returns
      # (matches the daily factors and decimal CRSP returns)
      across(all_of(factor_names), \(x) x / 100)
    )
}


# FF3 + risk-free rate
ff3_data <- read_ff_csv(
  download_ff_csv(
    "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/ftp/F-F_Research_Data_Factors_CSV.zip",
    "F-F_Research_Data_Factors.*\\.CSV$"
  ),
  factor_names = c("mkt_rf", "smb", "hml", "rf")
)


# Carhart momentum factor (UMD) for FF4 alphas
mom_data <- read_ff_csv(
  download_ff_csv(
    "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/ftp/F-F_Momentum_Factor_CSV.zip",
    "F-F_Momentum_Factor.*\\.CSV$"
  ),
  factor_names = "umd",
  skip = 13 # momentum file has a longer header than the FF research data files
)


# FF5 — keep only RMW and CMA, the rest overlap with ff3_data
ff5_extra <- read_ff_csv(
  download_ff_csv(
    "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/ftp/F-F_Research_Data_5_Factors_2x3_CSV.zip",
    "F-F_Research_Data_5_Factors_2x3.*\\.CSV$"
  ),
  factor_names = c("mkt_rf", "smb", "hml", "rmw", "cma", "rf")
) |>
  select(date, rmw, cma)


# combine into a single ff_factors
ff_factors <- ff3_data |>
  left_join(mom_data, join_by(date)) |>
  left_join(ff5_extra, join_by(date))


# clean up
rm(ff3_data, mom_data, ff5_extra)
gc()


# Output - Save monthly factors ---------------------------------------------

write_parquet(ff_factors, glue("{data_path}/01.03_ff_factors_monthly.parquet"))

# Define the global parameters for the project

# run the below code in the console to set your .Renviron
# usethis::edit_r_environ('project')

# put relevant paths to folders on your local machine
# DATA_PATH = 'PATH TO YOUR DATA ON DROPBOX'

# save and restart R to get the environment to update

# now create a global environment script to create global project parameters

# reference file paths to Dropbox folder
data_path <- Sys.getenv("DATA_PATH")
table_path <- Sys.getenv("TABLE_PATH")
figure_path <- Sys.getenv("FIGURE_PATH")


# data collection dates
# ymd() parses a YYYYMMDD number into a Date object
data_collection_start_date = ymd(19850101)
data_collection_end_date = ymd(20100101)


# sample period dates
sample_start_date = ymd(19860101)
sample_end_date = ymd(20071231)
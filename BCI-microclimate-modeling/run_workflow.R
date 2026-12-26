# Run from the project root after filling data paths and installing packages.
source("code/00_preflight.R")
source("code/01_data_cleaning_and_manipulation.R")
# Stop before fitting if the regenerated data differ from the final benchmark.
source("code/00_check_weekly.R")
source("code/02_modeling.R")
source("code/03_figure_creation.R")

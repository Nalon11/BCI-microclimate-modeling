# Run with: Rscript code/00_import_smithsonian_csv.R path/to/BCI_microclimate_15min.csv
# Run from the project root. Creates the canonical schema from the published CSV.
# An existing checkpoint is never overwritten.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Supply exactly one path to the Smithsonian 15-minute CSV.")
library(readr)
library(lubridate)
original <- c("Date", "Logger_ID", "Temperature", "RelativeHumidity", "DewPoint",
              "VPD", "Latitude", "Longitude", "Unit_height")
dat <- read_csv(args[1], col_types = cols(Date = col_datetime(), Logger_ID = col_character(),
                Temperature = col_double(), RelativeHumidity = col_double(),
                DewPoint = col_double(), VPD = col_double(), Latitude = col_double(),
                Longitude = col_double(), Unit_height = col_double(), .default = col_skip()))
stopifnot(identical(names(dat), original), nrow(dat) == 1064896L,
          !anyNA(dat), length(unique(dat$Logger_ID)) == 21L)
dat$Date <- with_tz(dat$Date, "America/Panama")
out <- file.path("data", "microclimate", "cleaned", "BCI_microclim_20260410.rds")
if (file.exists(out)) stop("Checkpoint already exists; move it to a backup first.")
dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
saveRDS(dat, out)
message("Wrote ", out)

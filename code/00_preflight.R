# Run from the project root before the computationally intensive workflow.
required_packages <- c("here", "tidyverse", "lubridate", "terra", "dismo", "gbm",
                       "sf", "spdep", "lme4", "lmerTest", "broom.mixed",
                       "performance", "viridis", "forcats", "tidytext", "corrplot",
                       "ggspatial", "ggnewscale", "scales")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace,
                                              quietly = TRUE, FUN.VALUE = logical(1))]
if (length(missing_packages)) stop("Install missing packages: ", paste(missing_packages, collapse=", "))
if (getRversion() != "4.5.2") warning("Original recorded R version was 4.5.2; compare package versions.")
manifest <- read.csv("data/INPUT_MANIFEST.csv", stringsAsFactors = FALSE)
missing_files <- manifest$relative_path[!file.exists(manifest$relative_path)]
if (length(missing_files)) stop("Missing local inputs:\n", paste(missing_files, collapse="\n"))
sizes <- file.info(manifest$relative_path)$size
size_diff <- manifest$relative_path[sizes != manifest$bytes]
if (length(size_diff)) warning("Input file size differs from archived copy: ", paste(size_diff, collapse=", "),
                               "; compare hashes/contents (a regenerated RDS may differ in serialization).")
message("Preflight: package and required input existence checks completed.")

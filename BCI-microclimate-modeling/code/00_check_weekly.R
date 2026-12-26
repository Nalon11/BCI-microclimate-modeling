# Compare the regenerated weekly data with the supplied analytical benchmark.
# Compare only scientific columns (published CSV may contain added metadata).
library(readr)
generated_path <- file.path("data", "microclimate", "processed", "BCI_microclimate_model_data.csv")
reference_path <- file.path("data", "reference", "BCI_microclimate_model_data.csv")
candidate <- read_csv(generated_path, guess_max=10000, show_col_types=FALSE)
benchmark <- read_csv(reference_path, guess_max=10000, show_col_types=FALSE)
keys <- c("Logger_Location_ID", "week_start")
stopifnot(nrow(candidate) == 1625L, nrow(benchmark) == 1625L,
          !anyDuplicated(candidate[keys]), !anyDuplicated(benchmark[keys]))
# The public weekly CSV has two additional metadata fields; compare all 48
# scientific columns against either the original or published benchmark.
benchmark <- benchmark[, setdiff(names(benchmark), c("Field_Location_ID", "Sampling_scheme"))]
stopifnot(ncol(benchmark) == 48L, ncol(candidate) == 48L,
          setequal(names(benchmark), names(candidate)))
ord <- function(d) order(d$Logger_Location_ID, d$week_start)
result <- all.equal(as.data.frame(candidate[ord(candidate), names(benchmark)]),
                    as.data.frame(benchmark[ord(benchmark), ]), tolerance=1e-10,
                    check.attributes=FALSE)
if (!isTRUE(result)) stop("Weekly comparison differs from benchmark:\n", paste(result, collapse="\n"))
message("Weekly data match the final analytical benchmark at the specified numerical tolerance.")

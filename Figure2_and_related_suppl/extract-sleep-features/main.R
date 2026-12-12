source("library.R")
library(parallel)

if(!file.exists("paths.txt")) {
  stop("Please make a file called paths.txt with the format:
  root,cache
  path_to_root,path_to_cache")
}

paths <- read.table("paths.txt", header = TRUE, sep = ",")
ROOT <- as.character(paths$root)
ethoscope_cache <- as.character(paths$cache)

BATCHES <- gsub(x = list.files(ROOT, pattern="ID"), pattern ="ID", replacement = "")
N_JOBS <- 1

out <- parallel::mclapply(
  BATCHES,
  function(batch_id) {
    sleep_features <- analyse_ID_batch(
      batch_id,
      root = ROOT,
      ethoscope_cache = ethoscope_cache,
      testing = FALSE,
      weighted = FALSE
    )
    message(sprintf(
      "Batch %s done (%d/%d)",
      batch_id,
      which(BATCHES == batch_id),
      length(BATCHES)
    ))
    sleep_features
  },
  mc.cores = N_JOBS
)

failed <- vapply(out, function(x) inherits(x, "try-error"), logical(1))
if (any(failed)) {
  stop(sprintf("These batches failed: %s", paste(BATCHES[failed], collapse = ", ")))
}

sleep_features <- data.table::rbindlist(lapply(out, `[[`, "features"))
dir.create("output", showWarnings = FALSE)
data.table::fwrite(file = "output/2026_kaempf_sleep_features.csv", x = sleep_features)

# Metadata of the flies (status OK) whose ethoscope database could not be found
missing_flies <- data.table::rbindlist(lapply(out, `[[`, "missing"), fill = TRUE)
data.table::fwrite(file = "output/2026_kaempf_missing_flies.csv", x = missing_flies)
message(sprintf("%d flies not found in the ethoscope database, see output/2026_kaempf_missing_flies.csv", nrow(missing_flies)))

source("library.R")
library(parallel)

if(!file.exists("paths.txt")) {
  stop("Please make a file called paths.txt with the format:
  root,cache
  path_to_root,path_to_cache")
}

paths <- read.table("paths.txt", header = TRUE, sep = ",")
# The environment variables (set by the top-level Makefile) take precedence over paths.txt
ROOT <- Sys.getenv("PD_ETHOSCOPE_ROOT", as.character(paths$root))
ethoscope_cache <- Sys.getenv("PD_ETHOSCOPE_CACHE", as.character(paths$cache))

BATCHES <- gsub(x = list.files(ROOT, pattern="ID"), pattern ="ID", replacement = "")
# Optionally restrict to some batches, e.g. PD_BATCHES="0082 0084"
if (Sys.getenv("PD_BATCHES") != "") BATCHES <- intersect(BATCHES, strsplit(Sys.getenv("PD_BATCHES"), "[ ,]+")[[1]])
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
metadata <- data.table::rbindlist(lapply(out, `[[`, "metadata"))
dir.create("output", showWarnings = FALSE)
data.table::fwrite(file = "output/2026_kaempf_sleep_features.csv", x = sleep_features)

# Metadata of the flies (status OK) whose ethoscope database could not be found,
# or whose tracking was too sparse to compute features (column reason)
missing_flies <- data.table::rbindlist(lapply(out, `[[`, "missing"), fill = TRUE)

# Flies (status OK) of IDs in the metadata that have no folder in ROOT, so they were never processed
# (same curation as analyse_ID_batch in library.R)
all_metadata <- data.table::fread(file.path("metadata", "metadata_combined_KO_with_ID0082-86.csv"))
all_metadata$date <- as.character(all_metadata$date)
all_metadata <- all_metadata[complete.cases(all_metadata) & status == "OK", ]
no_folder <- all_metadata[!ID %in% paste0("ID", BATCHES), ]
no_folder[, reason := sprintf("no folder %s in the ethoscope database", ID)]
missing_flies <- data.table::rbindlist(list(missing_flies, no_folder), fill = TRUE)
if (!"id" %in% names(missing_flies)) missing_flies[, id := NA_character_]
data.table::setorder(missing_flies, ID, machine_name, region_id)
missing_flies[, ethoscope_number := gsub(x = machine_name, replacement = "", pattern = "ETHOSCOPE_PV_")]
missing_flies[, missing_file := ifelse(is.na(id), paste0(date, "_HH-MM-SS_1", ethoscope_number, "bbd42625f433eb4bd2b44f811738e.db"), NA_character_)]
data.table::fwrite(file = "output/2026_kaempf_missing_flies.csv", x = missing_flies)
data.table::fwrite(file = "output/metadata.csv", x = metadata)

message(sprintf("%d flies missing from the sleep features, see output/2026_kaempf_missing_flies.csv", nrow(missing_flies)))

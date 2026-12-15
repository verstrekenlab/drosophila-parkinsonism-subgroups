# Make a publication copy of the ethoscope database that only contains the
# flies used in the paper.
#
# 1) build_pub_metadata(): starting from the original metadata, keep only the flies
#    that are used in the paper, i.e. discard
#      - flies whose status is not OK (dead, DEAD, empty, no_data) or with incomplete metadata
#      - flies whose ethoscope database could not be found
#      - park KO flies (genotypes in EXCLUDED_GENOTYPES)
#      - any other fly that is not in the sleep features (2026_kaempf_sleep_features.csv)
#    and write it to OUTPUT_METADATA (the original metadata is not modified).
# 2) clean_pub_database(): in ROOT_PUB (a copy of ROOT), remove every other fly:
#      - its ROI_<region_id> table is dropped
#      - its ROI_<region_id> column in CSV_DAM_ACTIVITY is set to NULL
#        (and emptied in the .txt DAM file next to the .db, a dump of that table)
#      - its ROI is painted black in every snapshot (IMG_SNAPSHOTS)
#    Recordings with none of the flies used in the paper are removed from ROOT_PUB.
#
# The original database (ROOT) is only read, never modified.
# The script is idempotent: databases that are already clean are skipped,
# so it can be rerun safely (e.g. after an interruption).
#
# Usage (from this folder):
#   Rscript cleanup.R            # dry run: writes the metadata and the plan, modifies nothing
#   Rscript cleanup.R --apply    # really modify ROOT_PUB

library(data.table)

ROOT <- "/media/vibflysleep/Elements/Natalie_data/ethoscope_results"
ROOT_PUB <- "/media/vibflysleep/Elements/Natalie_data/ethoscope_results_pub"

EXTRACT_FOLDER <- "../Figure2_and_related_suppl/extract-sleep-features"
METADATA_FILE <- file.path(EXTRACT_FOLDER, "metadata", "metadata_combined_KO_with_ID0082-86.csv")
FEATURES_FILE <- file.path(EXTRACT_FOLDER, "output", "2026_kaempf_sleep_features.csv")
OUTPUT_METADATA <- file.path(EXTRACT_FOLDER, "output", "2026_kaempf_metadata_pub.csv")
PLAN_FILE <- "cleanup_plan.csv"

# park KO flies, not part of the paper (Park1_21 is kept)
EXCLUDED_GENOTYPES <- c("Park KO", ";;park[KO]")

N_ROIS <- 20


#' Metadata of the flies used in the paper
#'
#' @param metadata_file original metadata (one row per fly)
#' @param features_file sleep features produced by extract-sleep-features/main.R
#' @param root ethoscope database (ROOT/ID*/...) used to find the .db of each fly
#' @param excluded_genotypes genotypes to discard
#' @return the rows of the original metadata of the flies kept, with their `id`
#'   and the path of their .db file relative to `root`
build_pub_metadata <- function(metadata_file, features_file, root = ROOT,
                               excluded_genotypes = EXCLUDED_GENOTYPES) {
  metadata <- data.table::fread(metadata_file)
  metadata$date <- as.character(metadata$date)
  metadata[, metadata_row := .I]
  n_total <- nrow(metadata)

  # 1) dead or excluded (same curation as extract-sleep-features/library.R)
  metadata <- metadata[complete.cases(metadata) & status == "OK", ]
  n_status <- n_total - nrow(metadata)

  # 3) park KO
  n_genotype <- nrow(metadata[genotype %in% excluded_genotypes, ])
  metadata <- metadata[!genotype %in% excluded_genotypes, ]

  # 2) not found in the ethoscope database
  linked <- data.table::rbindlist(lapply(split(metadata, by = "ID"), function(batch) {
    batch_dir <- file.path(root, batch$ID[1])
    if (!dir.exists(batch_dir)) return(NULL)
    batch <- suppressWarnings(suppressMessages(
      scopr::link_ethoscope_metadata(batch, result_dir = batch_dir)
    ))
    data.table::as.data.table(batch)[, .(
      metadata_row, id = as.character(id), path = vapply(file_info, function(x) x$path, character(1))
    )]
  }))
  n_not_found <- nrow(metadata) - nrow(linked)
  metadata <- merge(metadata, linked, by = "metadata_row")

  # 4) anything else not in the sleep features
  features <- data.table::fread(features_file, select = c("id", "genotype"))
  features_ids <- features[!genotype %in% excluded_genotypes, ]$id
  n_no_features <- nrow(metadata[!id %in% features_ids, ])
  metadata <- metadata[id %in% features_ids, ]
  missing_features <- setdiff(features_ids, metadata$id)
  if (length(missing_features) > 0) {
    warning(sprintf("%d flies in %s are not in the new metadata: %s",
                    length(missing_features), features_file,
                    paste(head(missing_features), collapse = ", ")))
  }

  message(sprintf(paste(
    "%d flies in the original metadata: %d dead or excluded, %d park KO,",
    "%d not found in the database, %d not in the sleep features -> %d flies kept"),
    n_total, n_status, n_genotype, n_not_found, n_no_features, nrow(metadata)))

  metadata[, file := sub(paste0("^", normalizePath(root), "/?"), "", normalizePath(path))]
  metadata[, c("metadata_row", "path") := NULL]
  data.table::setorder(metadata, ID, machine_name, date, region_id)
  metadata[]
}


#' List the ethoscope .db files under `root` (ignoring hidden/temporary files)
list_dbfiles <- function(root) {
  files <- list.files(root, pattern = "\\.db$", recursive = TRUE, full.names = TRUE)
  files[!grepl("^\\.", basename(files))]
}


#' Decide what to do with each .db file of `root`
#'
#' A fly is identified by the name of its .db file (the same recording can be
#' stored, as identical copies, in more than one ID folder: all copies are
#' treated the same way) and its region_id.
#' @return one row per .db file with the ROIs to keep and to delete, and the action:
#'   "clean" (delete some ROIs), "remove" (no fly kept: remove the recording) or "none"
make_cleanup_plan <- function(pub_metadata, root = ROOT_PUB) {
  kept <- pub_metadata[, .(keep = list(sort(unique(region_id)))), by = .(experiment_id = basename(file))]
  plan <- data.table::data.table(file = list_dbfiles(root))
  plan[, experiment_id := basename(file)]
  plan <- merge(plan, kept, by = "experiment_id", all.x = TRUE)
  plan[, keep := lapply(keep, function(x) if (is.null(x) || all(is.na(x))) integer(0) else as.integer(x))]
  plan[, delete := lapply(keep, function(x) setdiff(seq_len(N_ROIS), x))]
  plan[, action := ifelse(lengths(keep) == 0, "remove", ifelse(lengths(delete) > 0, "clean", "none"))]

  not_in_pub <- setdiff(kept$experiment_id, plan$experiment_id)
  if (length(not_in_pub) > 0) {
    warning(sprintf("%d recordings of the new metadata are not in %s: %s",
                    length(not_in_pub), root, paste(head(not_in_pub), collapse = ", ")))
  }
  plan[, .(file, experiment_id, action, keep, delete)]
}


#' Write the plan as a csv (the ROI lists as space separated strings)
write_plan <- function(plan, path = PLAN_FILE) {
  data.table::fwrite(
    plan[, .(file, action,
             keep = sapply(keep, paste, collapse = " "),
             delete = sapply(delete, paste, collapse = " "))],
    path
  )
}


#' Is this database already clean? (all the ROIs in `region_id` already deleted)
#' Everything is deleted in one transaction, so if the tracking tables are gone
#' and the DAM columns are NULL, the snapshots were blacked out too.
is_clean <- function(con, region_id) {
  tables <- DBI::dbListTables(con)
  if (any(sprintf("ROI_%d", region_id) %in% tables)) return(FALSE)
  if (!"CSV_DAM_ACTIVITY" %in% tables) return(TRUE)
  dam_columns <- intersect(sprintf("ROI_%d", region_id), DBI::dbListFields(con, "CSV_DAM_ACTIVITY"))
  if (length(dam_columns) == 0) return(TRUE)
  query <- sprintf("SELECT count(*) AS n FROM CSV_DAM_ACTIVITY WHERE %s",
                   paste(sprintf("%s IS NOT NULL", dam_columns), collapse = " OR "))
  DBI::dbGetQuery(con, query)$n == 0
}


#' Paint black the rectangles of `roi_map` in every snapshot of IMG_SNAPSHOTS
black_out_snapshots <- function(con, roi_map) {
  if (nrow(roi_map) == 0) return(invisible(NULL))
  snapshot_ids <- DBI::dbGetQuery(con, "SELECT id FROM IMG_SNAPSHOTS")$id
  for (snapshot_id in snapshot_ids) {
    img <- DBI::dbGetQuery(
      con, "SELECT img FROM IMG_SNAPSHOTS WHERE id = ?", params = list(snapshot_id)
    )$img[[1]]
    if (is.null(img) || length(img) == 0) next

    arr <- jpeg::readJPEG(img)   # height x width (x channels), values in [0, 1]
    height <- dim(arr)[1]
    width <- dim(arr)[2]
    for (i in seq_len(nrow(roi_map))) {
      # ROI_MAP uses pixel coordinates with origin at the top-left corner
      rows <- seq(max(1, roi_map$y[i] + 1), min(height, roi_map$y[i] + roi_map$h[i]))
      cols <- seq(max(1, roi_map$x[i] + 1), min(width, roi_map$x[i] + roi_map$w[i]))
      if (length(dim(arr)) == 3) {
        arr[rows, cols, ] <- 0
      } else {
        arr[rows, cols] <- 0
      }
    }
    new_img <- jpeg::writeJPEG(arr, target = raw(), quality = 0.95)
    DBI::dbExecute(
      con, "UPDATE IMG_SNAPSHOTS SET img = ? WHERE id = ?",
      params = list(list(new_img), snapshot_id)
    )
  }
}


#' Remove all trace of the flies in `region_id` from an ethoscope .db file
#'
#' 1) drops the table ROI_<region_id> (tracking data of that fly)
#' 2) sets the column ROI_<region_id> of CSV_DAM_ACTIVITY to NULL
#' 3) paints black the rectangle of that ROI (from ROI_MAP) in every snapshot
#'    of IMG_SNAPSHOTS
#' Finally the database is VACUUMed, so the deleted data does not stay
#' in the free pages of the file. Already clean databases are not modified.
#'
#' @param file path to the .db file (modified in place)
#' @param region_id integer vector of ROIs to delete (1 to 20)
#' @return TRUE if the file was modified, FALSE if it was already clean
delete_other_flies <- function(file, region_id) {

  region_id <- as.integer(region_id)
  con <- DBI::dbConnect(RSQLite::SQLite(), file)
  on.exit(DBI::dbDisconnect(con))

  if (is_clean(con, region_id)) {
    if (DBI::dbGetQuery(con, "PRAGMA freelist_count")[[1]] > 0) DBI::dbExecute(con, "VACUUM")
    return(invisible(FALSE))
  }

  tables <- DBI::dbListTables(con)
  if ("ROI_MAP" %in% tables) {
    roi_map <- data.table::as.data.table(DBI::dbGetQuery(con, "SELECT roi_idx, x, y, w, h FROM ROI_MAP"))
    roi_map <- roi_map[roi_idx %in% region_id, ]
  } else {
    warning(sprintf("%s has no ROI_MAP: its snapshots cannot be blacked out", file))
    roi_map <- data.table::data.table(roi_idx = integer(0))
  }

  DBI::dbWithTransaction(con, {
    # 1) drop the tracking table of each ROI
    for (roi in region_id) {
      DBI::dbExecute(con, sprintf("DROP TABLE IF EXISTS ROI_%d", roi))
    }
    # 2) activity counts
    if ("CSV_DAM_ACTIVITY" %in% tables) {
      dam_columns <- intersect(sprintf("ROI_%d", region_id), DBI::dbListFields(con, "CSV_DAM_ACTIVITY"))
      if (length(dam_columns) > 0) {
        DBI::dbExecute(con, sprintf("UPDATE CSV_DAM_ACTIVITY SET %s",
                                    paste(sprintf("%s = NULL", dam_columns), collapse = ", ")))
      }
    }
    # 3) snapshots
    black_out_snapshots(con, roi_map)
  })

  # reclaim the space and make sure the deleted data is really gone from the file
  DBI::dbExecute(con, "VACUUM")
  invisible(TRUE)
}


#' Empty the columns of the ROIs in `region_id` in the .txt DAM file of a recording
#' The .txt is a tab separated dump of CSV_DAM_ACTIVITY:
#' id, date, time, 7 dummy fields, ROI_1 ... ROI_20
clean_dam_txt <- function(txt, region_id) {
  if (!file.exists(txt)) return(invisible(FALSE))
  dam <- data.table::fread(txt, sep = "\t", header = FALSE, colClasses = "character")
  if (ncol(dam) != 10 + N_ROIS) {
    warning(sprintf("%s has %d columns, expected %d: not modified", txt, ncol(dam), 10 + N_ROIS))
    return(invisible(FALSE))
  }
  columns <- 10 + as.integer(region_id)
  if (all(as.matrix(dam[, ..columns]) == "")) return(invisible(FALSE))
  dam[, (columns) := ""]
  data.table::fwrite(dam, txt, sep = "\t", col.names = FALSE, quote = FALSE)
  invisible(TRUE)
}


#' Remove a recording (its folder, with the .db and .txt) from the publication copy
remove_recording <- function(file, root = ROOT_PUB) {
  folder <- dirname(file)
  stopifnot(startsWith(normalizePath(folder), normalizePath(root)))
  unlink(folder, recursive = TRUE)
  # remove the parent folders (machine_name, machine_id, ID) left empty
  folder <- dirname(folder)
  while (normalizePath(folder) != normalizePath(root) &&
         length(list.files(folder, all.files = TRUE, no.. = TRUE)) == 0) {
    unlink(folder, recursive = TRUE)
    folder <- dirname(folder)
  }
}


#' Apply the plan to the publication copy
clean_pub_database <- function(plan, root = ROOT_PUB, original_root = ROOT) {
  stopifnot(normalizePath(root) != normalizePath(original_root))
  todo <- plan[action != "none", ]
  for (i in seq_len(nrow(todo))) {
    file <- todo$file[i]
    stopifnot(startsWith(normalizePath(file), normalizePath(root)))
    if (todo$action[i] == "remove") {
      message(sprintf("[%d/%d] remove %s", i, nrow(todo), file))
      remove_recording(file, root)
    } else {
      modified <- delete_other_flies(file, todo$delete[[i]])
      clean_dam_txt(sub("\\.db$", ".txt", file), todo$delete[[i]])
      message(sprintf("[%d/%d] %s %s", i, nrow(todo), if (modified) "cleaned" else "already clean", file))
    }
  }
}


main <- function(apply = FALSE) {
  pub_metadata <- build_pub_metadata(METADATA_FILE, FEATURES_FILE, root = ROOT)
  data.table::fwrite(pub_metadata, OUTPUT_METADATA)
  message("Metadata of the flies kept written to ", OUTPUT_METADATA)

  plan <- make_cleanup_plan(pub_metadata, root = ROOT_PUB)
  write_plan(plan, PLAN_FILE)
  counts <- plan[, .N, by = action]
  message(sprintf(
    "%s: %d db files, %s. %d ROIs to delete. Plan written to %s",
    ROOT_PUB, nrow(plan), paste(sprintf("%d %s", counts$N, counts$action), collapse = ", "),
    sum(lengths(plan[action == "clean", ]$delete)), PLAN_FILE
  ))

  other_files <- setdiff(
    list.files(ROOT_PUB, recursive = TRUE, all.files = TRUE, full.names = TRUE),
    c(plan$file, sub("\\.db$", ".txt", plan$file))
  )
  if (length(other_files) > 0) {
    message(sprintf("%d other files in %s are not touched by this script, e.g. %s",
                    length(other_files), ROOT_PUB, paste(head(other_files, 3), collapse = ", ")))
  }

  if (apply) {
    clean_pub_database(plan, root = ROOT_PUB, original_root = ROOT)
  } else {
    message("Dry run: nothing was modified. Run `Rscript cleanup.R --apply` to clean ", ROOT_PUB)
  }
  invisible(plan)
}


if (sys.nframe() == 0) {
  main(apply = "--apply" %in% commandArgs(trailingOnly = TRUE))
}

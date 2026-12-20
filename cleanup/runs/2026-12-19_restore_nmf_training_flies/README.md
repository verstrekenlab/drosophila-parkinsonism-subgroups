# 2026-12-19: restore the NMF training flies in ethoscope_results_pub

`cleanup.R` with the NMF training set (`nmf_analysis/data/meta_train.csv`, 3923 flies)
added to the kept flies; new metadata `2026_kaempf_metadata_pub_v2.csv` (4246 flies:
3717 features and NMF training, 323 features only, 206 NMF training only).

* `cleanup_dryrun.log`: dry run, with the list of the 30 db files to restore (26.7 GB:
  10 recordings removed by the first cleanup, 20 with ROI tables dropped).
* `restore_plan.csv`: those files, the missing ROIs, size.
* `cleanup_apply.log`: `Rscript cleanup.R --apply` (1 h 33 min): 30 db (+ .txt) copied from
  `ethoscope_results` and compared with `cmp` (all identical), then cleaned (24 needed
  cleaning; the other 6 keep all their ROIs); the other 346 db files were already clean
  and were not modified.
* `verify.csv`: the 30 touched db files: kept ROI tables present, deleted ROI tables absent,
  DAM columns of deleted ROIs NULL (and empty in the .txt), `PRAGMA quick_check` ok: 30/30 ok.
* Before/after listing of `ethoscope_results_pub` (path, size, mtime): 636 files before, 656
  after (the 10 restored recordings, .db + .txt); 28 files changed, all of them restored ones;
  no other file changed.
* The original database (`ethoscope_results`) was only read. ID0067 ETHOSCOPE_PV_13 (recording
  started 2020-04-23, metadata date 2020-04-24) was copied as is from the original and cleaned
  in the publication copy only; its metadata were not changed (cleanup.R links its 20 training
  flies by machine name).

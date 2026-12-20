"""Write data/meta.csv: the flies whose sleep vectors enter the NMF.

The flies of the publication, i.e. extract-sleep-features/output/2026_kaempf_metadata_pub_v2.csv
(written by cleanup/cleanup.R; 4246 flies: the 4040 flies of the sleep features (status OK,
database found, park KO excluded) and the 206 other flies the NMF model of the paper was trained
on, see data/meta_train.csv). The publication copy of the ethoscope databases
(ethoscope_results_pub) only contains these flies. The model is applied to all of them.
Set PD_METADATA_PUB to read another file, and PD_BATCHES (e.g. "0082 0084") to keep
only some ID batches.
"""
import os
import re

import pandas as pd

from nmf_analysis import settings as s

METADATA = os.environ.get(
    "PD_METADATA_PUB",
    os.path.join(s.ROOT_DIR, "..", "extract-sleep-features", "output", "2026_kaempf_metadata_pub_v2.csv"),
)


def main() -> None:
    meta = pd.read_csv(METADATA, index_col=None)
    meta = meta.loc[:, ~meta.columns.str.startswith("Unnamed")]
    meta = meta[meta["status"] == "OK"].copy()
    meta["experiment_id"] = meta["ID"].map(lambda x: int(re.sub(r"\D", "", x)))
    batches = os.environ.get("PD_BATCHES", "").strip()
    if batches:
        keep = {int(b) for b in re.split(r"[ ,]+", batches)}
        meta = meta[meta["experiment_id"].isin(keep)]
    # columns used by GNU parallel first (genotype names can contain commas)
    cols = ["experiment_id", "machine_name", "region_id", "reference_hour", "date", "status", "genotype", "ID"]
    meta = meta[cols + [c for c in meta.columns if c not in cols]]
    meta.to_csv(s.DATA_DIR / "meta.csv", index=False)
    print(f"{len(meta)} flies written to {s.DATA_DIR / 'meta.csv'}")


if __name__ == "__main__":
    main()

"""Write data/meta.csv: the flies whose sleep vectors enter the NMF.

Same flies as the sleep features (extract-sleep-features/main.R): every fly of
metadata_combined_KO_with_ID0082-86.csv with complete metadata and status OK.
Set PD_BATCHES (e.g. "0082 0084") to keep only some ID batches.
"""
import os
import re

import pandas as pd

from nmf_analysis import settings as s

METADATA = os.path.join(
    s.ROOT_DIR, "..", "extract-sleep-features", "metadata", "metadata_combined_KO_with_ID0082-86.csv"
)


def main() -> None:
    meta = pd.read_csv(METADATA, index_col=None)
    meta = meta.loc[:, ~meta.columns.str.startswith("Unnamed")]
    meta = meta.dropna()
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

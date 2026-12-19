"""Pack the per-fly vectors written by generate_vector.py into one table.

data/transformed/<experiment>/<machine>/<region>/<behavior>.csv  (one file per fly)
  -> data/<behavior>.csv.xz  (one column per fly, named <experiment>/<machine>/<region>;
     xz -9e keeps the file ~3x smaller than gzip, losslessly)

The packed table is shipped in the repository so that the NMF figures can be made
without the ethoscope databases.
"""
import argparse
import lzma

import pandas as pd

from nmf_analysis import settings as s
from nmf_analysis.nmf import fly_key, packed_vectors_path
from nmf_analysis.utils import get_directory


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--behavior", default="ToSleepVector_aggregated")
    args = parser.parse_args()

    meta = pd.read_csv(s.DATA_DIR / "meta.csv")
    columns, missing = {}, []
    for _, exp in meta.iterrows():
        if exp.status != "OK":
            continue
        path = get_directory(s.DATA_TRANSFORMED, exp.experiment_id, exp.machine_name, exp.region_id) / f"{args.behavior}.csv"
        if path.exists():
            columns[fly_key(exp)] = pd.read_csv(path, index_col=0).iloc[:, 0]
        else:
            missing.append(exp)
    packed = pd.DataFrame(columns)
    with lzma.open(packed_vectors_path(args.behavior), "wt", preset=9 | lzma.PRESET_EXTREME) as handle:
        packed.to_csv(handle)
    print(f"{packed.shape[1]} flies packed into {packed_vectors_path(args.behavior)}")
    missing_path = s.DATA_DIR / f"{args.behavior}_missing_flies.csv"
    if missing:
        pd.DataFrame(missing).to_csv(missing_path, index=False)
        print(f"{len(missing)} flies of meta.csv without vector, listed in {missing_path}")
    elif missing_path.exists():
        missing_path.unlink()


if __name__ == "__main__":
    main()

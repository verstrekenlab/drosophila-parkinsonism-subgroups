"""Write data/meta_train.csv: the flies the published NMF model was trained on, in the same order.

The published per-fly NMF table of the paper (clustering/pdfKO/ToSleepVector_aggregated_5c_all_pdf.csv,
the pdf KO revision) lists the 3923 flies of the original analysis in the order of the original
metadata, followed by the 71 pdf KO flies, which were added afterwards by applying the trained
model (not used for training). The NMF fit depends on the order of the flies (see
ORDER_SENSITIVITY.md), so the training set and its order are taken from that file.
"""
import os

import pandas as pd

from nmf_analysis import settings as s

PUBLISHED = os.path.join(s.ROOT_DIR, "..", "clustering", "pdfKO", "ToSleepVector_aggregated_5c_all_pdf.csv")


def main() -> None:
    pub = pd.read_csv(PUBLISHED)
    pub = pub[pub["genotype"] != ";;pdf[KO]"].copy()
    meta = pd.DataFrame({
        "experiment_id": pub["experiment_id"].str.replace("ID", "").astype(int),
        "machine_name": pub["machine_name"],
        "region_id": pub["region_id"],
        "reference_hour": pd.to_datetime(pub["reference_hour"], format="%I:%M %p").dt.hour,
        "date": pd.to_datetime(pub["date"], format="%m/%d/%Y").dt.strftime("%Y-%m-%d"),
        "status": pub["status"],
        "genotype": pub["genotype"],
        "ID": pub["experiment_id"],
    })
    meta.to_csv(s.DATA_DIR / "meta_train.csv", index=False)
    print(f"{len(meta)} training flies written to {s.DATA_DIR / 'meta_train.csv'}")


if __name__ == "__main__":
    main()

"""Per-fly NMF components and plots, from notebooks/nmf-analysis.ipynb (run headless).

Reads data/meta.csv, the sleep vectors and models/<behavior>_<k>c_model.gz (train_models.py),
writes results/<behavior>_<k>c_all.csv (metadata + component_0..k-1 + cluster per fly)
and the figures of the notebook to $PD_FIGURES/Figure2 (or results/).
"""
import argparse

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402
import numpy as np  # noqa: E402
import pandas as pd  # noqa: E402
import seaborn as sns  # noqa: E402
import joblib  # noqa: E402

from nmf_analysis import settings as s  # noqa: E402
from nmf_analysis.nmf import apply_model  # noqa: E402


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--behavior", default="ToSleepVector_aggregated")
    parser.add_argument("--smoothing_sigma", default=5, type=int)
    parser.add_argument("--nb_components", default=5, type=int)
    args = parser.parse_args()
    behavior, k = args.behavior, args.nb_components

    df_meta = pd.read_csv(s.DATA_DIR / "meta.csv")
    df_vec_meta, W = apply_model(behavior, k, args.smoothing_sigma, df_meta)
    df_vec_meta = df_vec_meta.reset_index(drop=True)

    df_components = pd.DataFrame(data=W.T, columns=[f"component_{i}" for i in range(k)])
    df_cluster = pd.DataFrame(data=np.argmax(W, axis=0), columns=["cluster"])
    df = pd.concat([df_vec_meta, df_components, df_cluster], axis=1)
    out = s.RESULTS_DIR / f"{behavior}_{k}c_all.csv"
    df.to_csv(out, index=False)
    print(f"Per-fly components written to {out}")

    # Components (one heatmap per component, as in the notebook)
    model = joblib.load(s.MODEL_DIR / f"{behavior}_{k}c_model.gz")
    comp = pd.DataFrame(data=model.W)
    fig, ax = plt.subplots(ncols=k, figsize=(k, 10))
    for i in range(k):
        sns.heatmap(comp[[i]], ax=ax[i], cbar=False)
        if i > 0:
            ax[i].axes.get_yaxis().set_visible(False)
    plt.tight_layout()
    fig.savefig(s.FIGURES_DIR / f"Fig2d_{behavior}_{k}c_components_heatmaps.png")
    plt.close(fig)

    # Fraction of flies per dominant component, per genotype
    order = df.genotype.unique()
    counts = df.groupby("genotype").size()
    g = (
        df.groupby("genotype")["cluster"].value_counts(normalize=True).mul(100)
        .rename("percent").reset_index()
        .pipe((sns.catplot, "data"), y="genotype", x="percent", hue="cluster", kind="bar",
              height=12, aspect=0.5, order=order)
    )
    g.set(yticklabels=[f"{t}\n (n={counts.loc[t]})" for t in order])
    g.savefig(s.FIGURES_DIR / f"NMF_{behavior}_{k}c_cluster_per_genotype.png")
    plt.close("all")

    # Components per genotype (cf. Supplementary Fig. 4g-k)
    fig, ax = plt.subplots(nrows=k, figsize=(10, k * 5))
    df.boxplot([f"component_{i}" for i in range(k)], by="genotype", ax=ax)
    for axis in ax:
        labels = [f"{t.get_text()}\n (n={counts.loc[t.get_text()]})" for t in axis.get_xticklabels()]
        axis.set_xticklabels(labels, rotation=45, ha="right")
        axis.xaxis.label.set_visible(False)
    plt.tight_layout()
    fig.savefig(s.FIGURES_DIR / f"NMF_{behavior}_{k}c_components_per_genotype.png")
    plt.close(fig)


if __name__ == "__main__":
    main()

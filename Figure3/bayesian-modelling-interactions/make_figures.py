"""Figure 3 plots of the Bayesian genetic-interaction analysis (tier 1, `make figures`).

Headless version of the plotting cells of 2025-09-17_Bayesian-modelling_view.ipynb.
Input: processed/<run>_output.csv (shipped; regenerate with `make bayes`).
Outputs: processed/<run>_genetic_interactions_dist_95hdi.csv and, in $PD_FIGURES/Figure3
(or figures/), <run>_correlation.png and <run>_interaction_strength.{png,svg}.

Fig. 3f: the signed GI strength (mean observed - expected normalised depolarisation) of each
gene pair, clustered (Euclidean distance, WPGMA linkage) -> processed/<run>_gi_strength_matrix.csv,
processed/<run>_gi_clusters.csv and Fig3f_<run>_gi_strength_clustermap.{png,svg}.
"""
import itertools
import os
import re

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402
import numpy as np  # noqa: E402
import pandas as pd  # noqa: E402
import seaborn as sns  # noqa: E402
from matplotlib.colors import LinearSegmentedColormap, TwoSlopeNorm  # noqa: E402
from scipy.cluster.hierarchy import dendrogram, fcluster, linkage  # noqa: E402
from scipy.spatial.distance import pdist  # noqa: E402

prefix = os.environ.get("PD_BAYES_RUN", "2025-09-17")
fig_dir = os.path.join(os.environ["PD_FIGURES"], "Figure3") if os.environ.get("PD_FIGURES") else "figures"
os.makedirs(fig_dir, exist_ok=True)

data = pd.read_csv(f"processed/{prefix}_output.csv", index_col=0)

plt.scatter(
    data.loc[data["side"] == "decrease", "mean(observed-expected)"],
    data.loc[data["side"] == "decrease", "dist_0"],
    color="b", label="Decrease",
)
plt.scatter(
    data.loc[data["side"] == "increase", "mean(observed-expected)"],
    data.loc[data["side"] == "increase", "dist_0"],
    color="r", label="Increase",
)
plt.scatter(
    data.loc[data["side"] == "neutral", "mean(observed-expected)"],
    data.loc[data["side"] == "neutral", "dist_0"],
    color="g", label="Neutral",
)
plt.legend()
plt.plot([0, 2], [0, 2], color="k")
plt.savefig(os.path.join(fig_dir, f"{prefix}_correlation.png"))
plt.close()

mutants = list(sorted(set(data["single_mutant_0"].unique().tolist() + data["single_mutant_1"].unique().tolist())))
data_plot = np.zeros((len(mutants), len(mutants)))
data_plot[:] = np.nan
for mutant1, mutant2 in itertools.combinations(mutants, 2):
    i = mutants.index(mutant1)
    j = mutants.index(mutant2)
    dist = data.loc[
        ((data["single_mutant_0"] == mutant1) & (data["single_mutant_1"] == mutant2))
        | ((data["single_mutant_1"] == mutant1) & (data["single_mutant_0"] == mutant2)),
        "dist_0",
    ]
    if dist.shape[0] == 1:
        dist = dist.item()
        data_plot[i, j] = dist
        data_plot[j, i] = dist
    else:
        print(f"Pair not available: {mutant1}, {mutant2}")

data_plot = pd.DataFrame(data_plot)
data_plot.columns = mutants
data_plot.index = mutants
data_plot.to_csv(f"processed/{prefix}_genetic_interactions_dist_95hdi.csv")

plt.figure(figsize=(20, 20))
sns.heatmap(data_plot, annot=False, cmap="viridis", fmt=".1f", linewidths=0.5)
plt.title("Interaction strength")
plt.xlabel("Genes")
plt.ylabel("Genes")
plt.savefig(os.path.join(fig_dir, f"{prefix}_interaction_strength.png"))
plt.savefig(os.path.join(fig_dir, f"{prefix}_interaction_strength.svg"))
plt.close()

# Fig. 3f: signed GI strength, clustered
# Genes in this order reproduce the published leaf order of Fig. 3f (the clustering itself does
# not depend on it; it only decides which way each branch of the dendrogram is drawn).
published_order = [
    "Punch[KO-WS/+]", "auxilin[KO-WS/+]", "Pink1[KO-WS/y]", "omi[KO-WS/+]", "park[1/+]",
    "Vps35[KO-WS/+]", "nutcracker[KO-WS/+]", "anne[KO-WS/+]", "Vps13[KO-WS/+]", "Gdh[KO-WS/+]",
    "Chchd2[KO-WS/y]", "Rab39[KO-WS/y]", "loqs[KO-WS/+]", "Coq2[KO-WS/+]", "VhaM8.9[KO-WS/+]",
    "Rme-8[KO-WS/+]", "gba[KO-w+/+]", "Synj[KO-WS/+]", "Tango14[KO-WS/+]",
    "Dj1a[KO-WS/+];Dj1b[KO-WS/+]", "Lrrk[KO-WS/+]", "iPLA2-VIA[KO-WS/+]", "VAC14[KO-WS/+]",
    "eIF4G[KO-WS/+]",
]
assert sorted(published_order) == mutants, set(published_order) ^ set(mutants)
gi = pd.DataFrame(np.nan, index=published_order, columns=published_order)
for _, row in data.iterrows():
    gi.loc[row["single_mutant_0"], row["single_mutant_1"]] = row["mean(observed-expected)"]
    gi.loc[row["single_mutant_1"], row["single_mutant_0"]] = row["mean(observed-expected)"]
gi.to_csv(f"processed/{prefix}_gi_strength_matrix.csv")

# Euclidean distance between genes (diagonal set to 0), WPGMA linkage (= R hclust "mcquitty")
Z = linkage(pdist(gi.fillna(0).values, "euclidean"), "weighted")
leaves = [published_order[i] for i in dendrogram(Z, no_plot=True)["leaves"]]
clusters = fcluster(Z, 2, "maxclust")
first = clusters[published_order.index(leaves[0])]
gi_groups = pd.DataFrame({"gene": published_order, "GI": ["GI1" if c == first else "GI2" for c in clusters]})
gi_groups.to_csv(f"processed/{prefix}_gi_clusters.csv", index=False)


# The two clusters must be the GI1/GI2 groups used for Fig. 3g (Figure3/jaccard/Jaccard.R)
def jaccard_key(gene):
    return re.sub(r"[^a-z0-9]", "", gene.split("[")[0].lower()).replace("auxillin", "auxilin")


def jaccard_key_repo(gene):
    return "".join(jaccard_key(g) for g in gene.split(";"))


jaccard_src = open("../jaccard/Jaccard.R").read()
for group in ("GI1", "GI2"):
    names = re.search(rf"^{group} <- c\((.*)\)", jaccard_src, re.M).group(1)
    expected = {jaccard_key(n.strip().strip('"')) for n in names.split(",")}
    found = {jaccard_key_repo(g) for g in gi_groups.loc[gi_groups["GI"] == group, "gene"]}
    assert expected == found, (group, expected ^ found)
assert leaves == published_order, leaves
print("Fig. 3f: clusters equal GI1/GI2 of Jaccard.R; all 24 leaves in the published order")

cmap = LinearSegmentedColormap.from_list("gi", ["#0000ff", "#ffffff", "#ff0000"])
cmap.set_bad("#b4b4b4")
g = sns.clustermap(
    gi, row_linkage=Z, col_linkage=Z, cmap=cmap, norm=TwoSlopeNorm(vcenter=0, vmin=-1, vmax=1.3),
    mask=gi.isna(), linewidths=0.5, linecolor="#999999", figsize=(9, 9), dendrogram_ratio=0.15,
    cbar_pos=(1.0, 0.35, 0.025, 0.3), cbar_kws={"label": "GI strength (observed - expected)"},
)
g.ax_heatmap.set_xlabel("")
g.ax_heatmap.set_ylabel("")
for ext in ("png", "svg"):
    g.savefig(os.path.join(fig_dir, f"Fig3f_{prefix}_gi_strength_clustermap.{ext}"), dpi=150, bbox_inches="tight")
plt.close("all")
print(f"Figures written to {fig_dir}")

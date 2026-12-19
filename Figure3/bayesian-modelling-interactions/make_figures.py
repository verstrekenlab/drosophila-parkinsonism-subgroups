"""Figure 3 plots of the Bayesian genetic-interaction analysis (tier 1, `make figures`).

Headless version of the plotting cells of 2025-09-17_Bayesian-modelling_view.ipynb.
Input: processed/<run>_output.csv (shipped; regenerate with `make bayes`).
Outputs: processed/<run>_genetic_interactions_dist_95hdi.csv and, in $PD_FIGURES/Figure3
(or figures/), <run>_correlation.png and <run>_interaction_strength.{png,svg}.
"""
import itertools
import os

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402
import numpy as np  # noqa: E402
import pandas as pd  # noqa: E402
import seaborn as sns  # noqa: E402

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
print(f"Figures written to {fig_dir}")

"""Summarise the per-pair Bayesian models written by run.py (tier 2, `make bayes`).

Headless version of the computation cells of 2025-09-17_Bayesian-modelling_view.ipynb:
reads models/<run>_models/, processed/genetic_interactions_database.csv,
processed/gene_pairs.yaml and the gene-name table of the raw ERG data, and writes
processed/<run>_output.csv (95% HDI of the interaction term per gene pair), which
make_figures.py turns into the Figure 3 plots.

<run> is $PD_BAYES_RUN (default 2025-09-17, the run used in the paper).
"""
import os.path

import arviz as az
import numpy as np
import pandas as pd
import yaml
from tqdm.auto import tqdm

from utils import load_trace, min_distance_to_interval

RAW = os.path.join(os.environ.get("PD_DATA_RAW", "../../data/raw"), "erg")
prefix = os.environ.get("PD_BAYES_RUN", "2025-09-17")
out_folder = f"models/{prefix}_models/"

RANDOM_SEED = 58
rng = np.random.default_rng(RANDOM_SEED)

all_data = pd.read_csv("processed/genetic_interactions_database.csv")
with open("processed/gene_pairs.yaml") as handle:
    gene_pairs = yaml.load(handle, yaml.SafeLoader)

mean_depol = all_data.groupby("Genotype").agg({"metric_norm": np.mean}).reset_index()
double_index = all_data[["Genotype", "Double"]].drop_duplicates()
assert (double_index.value_counts("Genotype") == 1).all()
mean_depol = mean_depol.merge(double_index, on="Genotype")

records = []
delta_z = {}
metric = "metric_norm"
for pair_id in tqdm(gene_pairs.keys(), total=len(gene_pairs)):
    genes = gene_pairs[pair_id]
    fname = f"{out_folder}/model_{str(pair_id).zfill(3)}.nc"
    if not os.path.exists(fname):
        continue
    trace = load_trace(f"{out_folder}/model_{str(pair_id).zfill(3)}.pkl")

    with open(f"{out_folder}/model_{str(pair_id).zfill(3)}.txt", "r") as handle:
        genes = handle.read().split("\n")

    hdi = az.hdi(trace, var_names=["interaction"], hdi_prob=0.95).to_array().values.flatten().tolist()

    expected_dm = (
        mean_depol.loc[mean_depol["Genotype"] == genes[0], "metric_norm"].item()
        * mean_depol.loc[mean_depol["Genotype"] == genes[1], "metric_norm"].item()
    )
    observed_dm = all_data.loc[all_data["Genotype"] == genes[2], "metric_norm"].values
    dz = observed_dm - expected_dm
    delta_z[pair_id] = dz

    records.append((pair_id, hdi[0], hdi[1], np.mean(observed_dm), expected_dm, np.mean(dz)))

data = pd.DataFrame(records, columns=["pair_id", "hdi0", "hdi1", "observed", "expected", "mean(observed-expected)"])
pair_ids = data["pair_id"].values
for id in [pair for pair in gene_pairs if pair not in pair_ids]:
    print(f"Data not available: {gene_pairs[id]}")


# format gene names
def remove_gene_suffix(gene):
    return gene.replace("_+", "").replace("_y", "")


data["single_mutant_0"] = [remove_gene_suffix(gene_pairs[pair_id][0]) for pair_id in data["pair_id"]]
data["single_mutant_1"] = [remove_gene_suffix(gene_pairs[pair_id][1]) for pair_id in data["pair_id"]]

good_names = pd.read_csv(os.path.join(RAW, "250911_list_correct_names.txt"), sep=" ")
good_names = good_names.loc[~good_names["correct_name"].isna()]
good_names = {remove_gene_suffix(row["original_name"]): remove_gene_suffix(row["correct_name"]) for _, row in good_names.iterrows()}

data["single_mutant_0"] = [good_names[gene] if gene in good_names else gene for gene in data["single_mutant_0"]]
data["single_mutant_1"] = [good_names[gene] if gene in good_names else gene for gene in data["single_mutant_1"]]
data["dist_0"] = [min_distance_to_interval((row["hdi0"], row["hdi1"]), 0)[0] for _, row in data.iterrows()]
data["side"] = [min_distance_to_interval((row["hdi0"], row["hdi1"]), critical_value=0)[1] for _, row in data.iterrows()]
data.to_csv(f"processed/{prefix}_output.csv")
print(f"{len(data)} gene pairs written to processed/{prefix}_output.csv")

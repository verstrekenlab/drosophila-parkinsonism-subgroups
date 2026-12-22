# drosophila-parkinsonism-subgroups

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.18032709.svg)](https://doi.org/10.5281/zenodo.18032709)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)

Analysis code for:

> Kaempf, N., Valadas, J. S., Robberechts, P., Schoovaerts, N., Praschberger, R., Ortega, A., *et al.*
> **Behavioral screening defines the molecular Parkinsonism-related subgroups in *Drosophila*.**
> *Nature Communications* **17**, 3761 (2026). https://doi.org/10.1038/s41467-026-70303-8

This repository contains the scripts and notebooks used to compute the sleep
features of the PD-gene mutant collection, cluster the mutants into subgroups,
model genetic interactions, and produce the related figures.


## Quick start

```sh
git clone https://github.com/verstrekenlab/drosophila-Parkinsonism-subgroups
cd drosophila-Parkinsonism-subgroups
make envs       # once: creates 4 conda environments (needs mamba or conda, git, internet)
make figures    # rebuilds every figure the shipped derived tables allow -> figures/
```

Requirements: Linux x86-64, [mamba](https://mamba.readthedocs.io) (or conda), GNU make and git.
No raw data are needed for `make figures`. Each step runs in its own environment through
`mamba run -n <env>`; you never need to activate an environment yourself.

The analysis has two tiers:

| Tier | Command | Needs | Runtime (64-core workstation) |
|---|---|---|---|
| Environments | `make envs` | internet | ~15 min with a warm package cache (R 1-2 min, NMF 8 min: compiles the scikit-learn fork, Bayes 1-2 min, scanpy <1 min); longer on a fresh machine |
| 1. Figures from derived tables | `make figures` | nothing else | 16 min, 1 GB RAM (fresh clone, busy 64-core workstation). Almost all of it is training the NMF model (`make fig2-nmf`, 14 min); `make fig3 fig4` takes under 30 s and the R parts of `make fig2` about 15 s. Outputs are deterministic: two runs gave identical NMF results |
| 2. Everything from raw data | `make get_data`, then `make raw` (or the single targets below) | `data/raw/` (see [`data/README.md`](data/README.md)) | many hours, see below |

Tier 2 regenerates the derived tables that tier 1 reads, *in place* (they are tracked by
git), so after a tier-2 run `git status` / `git diff` show whether anything changed.

| Tier-2 target | What it regenerates | Runtime / memory |
|---|---|---|
| `make features` | per-fly sleep features `extract-sleep-features/output/2026_kaempf_sleep_features.csv` (main.R) | ~6.5 h, 8.7 GB RAM for all batches; 4 min 49 s, 1.9 GB for one batch (`BATCHES=0082`) |
| `make traces-data` | `sleep-trace-plot/output/plot_data_summ.csv` (input of Fig. 2b/f/g) | 4 min for one batch (`BATCHES=0082`); all batches run in parallel |
| `make nmf` | per-fly NMF sleep vectors `nmf_analysis/data/ToSleepVector_aggregated.csv.xz` (input of Fig. 2c/d) | about 2 h 15 min for the 4040 sleep-feature flies (plus 25 min for the 206 other NMF training flies) with 20 parallel jobs on a busy workstation, reading the databases from a USB drive (disk-bound); 1.9 GB RAM; packing 2 min 40 s |
| `make bayes` | `Figure3/bayesian-modelling-interactions/processed/<run>_output.csv` (input of the Fig. 3 plots), via one PyMC model per gene pair | 1 h 36 min, 0.55 GB RAM, 12 GB of model traces in `models/<run>_models/` (276 pairs). A rerun (`BAYES_RUN=repro-test`) reproduced the paper run: 95% HDI bounds within 0.007, and 275/276 pairs got the same call (anne/Tango14 sits on the edge: lower HDI bound 0.003 vs -0.001). The model files of the paper run itself are not available (the old `models` symlink pointed to a drive that no longer holds them); `make bayes` with the default `BAYES_RUN=2025-09-17` regenerates them in `models/2025-09-17_models/`, where `2025-09-17_Bayesian-modelling_view.ipynb` reads them |
| `make scrna` | Supplementary Fig. 11 (runs `FigureS6.ipynb` headless) | needs the two `.h5ad` atlases (not tested here) |

Options: `DATA_RAW=/path/to/raw` (default `data/raw`), `FIGURES=/path` (default `figures`),
`BATCHES="0082 0084"` (only some ethoscope batches), `BAYES_RUN=<name>` (default `2025-09-17`,
the run of the paper), `SEED=<n>` (permutation test), `NMF_JOBS=<n>`.

## Figures

All outputs go to `figures/<Figure>/`. Panel letters follow the published article.

| Panel | Command | Script | Input (shipped unless noted) | Output (`figures/…`) |
|---|---|---|---|---|
| Fig. 2b, 2f, 2g – sleep traces (pdf KO; iPLA2-VIA, Rab39; park, Pink1) | `make fig2` | `Figure2_and_related_suppl/sleep-trace-plot/plot_data.R` | `sleep-trace-plot/output/plot_data_summ.csv` (tier 2: `analyse_plot_data.R` from the databases + `sleep-trace-plot/metadata/*.csv`) | `Figure2/Fig2b_f_g_sleep_traces.{svg,png}` |
| Fig. 2c – per-fly sleep vectors (smoothed) | `make fig2` | `nmf_analysis/scripts/train_models.py` | `nmf_analysis/data/ToSleepVector_aggregated.csv.xz`, `nmf_analysis/data/meta_train.csv` (training set of the paper), `nmf_analysis/data/meta.csv` (tier 2: `generate_vector.py`) | `Figure2/Fig2c_ToSleepVector_aggregated_5c_heatmap.png` |
| Fig. 2d – the 5 NMF components | `make fig2` | `nmf_analysis/scripts/train_models.py`, `apply_model.py` | as Fig. 2c | `Figure2/Fig2d_*_components*.png`; per-fly components in `nmf_analysis/results/ToSleepVector_aggregated_5c_all.csv`; per-genotype plots `Figure2/NMF_*.png` |
| Fig. 2e – heatmap and hierarchical clustering | `make fig2` | `clustering/hierarchical_clustering_and_PCA.R` | `clustering/scale_sleep5.csv`, `clustering/summary_results_PDcollection_stats.csv` | `Figure2/Fig2e_heatmap_hierarchical_clustering.pdf`, `combined_*.xlsx` |
| Suppl. Fig. 8a-c – PCA, scree plot, cos2 | `make fig2` | same | same | `Figure2/SuppFig8*.pdf` |
| Suppl. Fig. 10b – clustering with pdf KO | `make fig2` | `clustering/pdfKO/scaling_pdfKO_with_PD_mutants.R`, `clustering_pdfKO.R` | `clustering/pdfKO/*.csv` | `SuppFig10/SuppFig10b_heatmap_clustering_with_pdfKO.pdf`, `*.xlsx` |
| Fig. 3f – genetic-interaction (GI) strength and Bayesian model | `make fig3` | `Figure3/bayesian-modelling-interactions/make_figures.py` | `processed/2025-09-17_output.csv` (tier 2: `run.py` + `summarise_models.py` from `data/raw/erg/`) | Fig. 3f: `Figure3/Fig3f_2025-09-17_gi_strength_clustermap.{png,svg}` (signed GI strength = mean observed - expected normalised depolarisation; Euclidean distance, WPGMA linkage; its two clusters are the GI1/GI2 groups of Fig. 3g), `processed/2025-09-17_gi_strength_matrix.csv`, `processed/2025-09-17_gi_clusters.csv`; also `Figure3/2025-09-17_interaction_strength.{png,svg}` (distance of the 95% HDI of the model interaction term from 0), `2025-09-17_correlation.png`, `processed/2025-09-17_genetic_interactions_dist_95hdi.csv` |
| Fig. 3g – Jaccard similarity and permutation test | `make fig3` | `Figure3/jaccard/Jaccard.R`, `make_gi_sleep_database.R`, `shuffle_gi.R` | groups written in the scripts | `Figure3/Fig3g_jaccard*.txt` |
| Fig. 4 – Fisher's exact test (Q10 vs R55 rescue per subgroup) | `make fig4` | `Figure4/Fishers exact test for Q10 R55.R` | counts written in the script | `Figure4/Fisher_test_Q10_R55.txt` |
| Suppl. Fig. 11a-c – PD-gene expression in brain and body atlases | `make scrna` (tier 2 only) | `Parkinsonism_gene_expression_flybrain_body/FigureS6.ipynb` | `data/raw/scrna/*.h5ad` (not shipped) | `FigureS11/*.pdf`, `*.png`, executed notebook |

Expected values: Fig. 3g Jaccard 0.27 (A–GI1), 0.56 (A–GI2), 0.43 (B–GI1), 0.11 (B–GI2);
the permutation p-value for A–GI2/B–GI1 is ≈0.013 (paper: 0.0124; it depends on the random seed,
which the original script did not fix). Fig. 4: p = 0.00082. Suppl. Fig. 8: PC1 + PC2 = 58% of the variance.

### Figures or steps not covered by this repository

These panels have no code here (they were made with other tools, e.g. GraphPad Prism or
Excel, or the code was not kept); they are listed so that nobody looks for them:

* Fig. 1, Fig. 2a (scheme), Fig. 3a-e (scheme, ERG statistics and traces), Fig. 4a-d
  (imaging), Suppl. Figs. 1-3, 12, 13. The Fig. 3f annotations (GI 1/GI 2 labels, cut line,
  behaviour-group colour boxes) are not drawn by the code.
* Suppl. Fig. 4a-d and 4g-k (per-genotype box plots and statistics), 4e-f (elbow and
  Calinski-Harabasz curves), Suppl. Figs. 5-7 (correlations), Suppl. Fig. 9 (leave-one-feature-out
  robustness), Suppl. Fig. 10a (= Fig. 2e).
* The step from per-fly values to the per-genotype tables used by Fig. 2e:
  `clustering/summary_results_PDcollection_stats.csv` (scaled mean sleep features per genotype)
  and `clustering/scale_sleep5.csv` (scaled mean NMF components per genotype). For the pdf KO
  revision the second step is in `clustering/pdfKO/scaling_pdfKO_with_PD_mutants.R`; for the
  main figure the per-fly components that produced `scale_sleep5.csv` are not available.
  Recomputing the first table from the current `main.R` output with mean + `scale()`
  gives correlations of 0.53-0.99 per feature with the shipped one, not an exact match.
* The trained 5-component NMF model of the paper is not available; `make figures` retrains it
  (`random_state=0`) on the shipped vectors of the paper's training flies, in the paper's order
  (`nmf_analysis/data/meta_train.csv`; the fit depends on the order of the flies). The result
  matches the published per-fly components (r = 0.995-0.997, 99.5% of flies in the same cluster)
  and `clustering/scale_sleep5.csv` (r >= 0.9987, same A/B split), see `nmf_analysis/README.md`.

## Repository layout

| Folder / file | Figure(s) | Environment |
|---|---|---|
| [`Figure2_and_related_suppl/extract-sleep-features/`](Figure2_and_related_suppl/extract-sleep-features) | per-fly sleep features (`main.R`, `library.R`) | `pd-subgroups-r` |
| [`Figure2_and_related_suppl/sleep-trace-plot/`](Figure2_and_related_suppl/sleep-trace-plot) | Fig. 2b/f/g | `pd-subgroups-r` |
| [`Figure2_and_related_suppl/clustering/`](Figure2_and_related_suppl/clustering) | Fig. 2e, Suppl. Fig. 8, Suppl. Fig. 10b (`pdfKO/`) | `pd-subgroups-r` |
| [`Figure2_and_related_suppl/nmf_analysis/`](Figure2_and_related_suppl/nmf_analysis) | Fig. 2c/d (NMF) | `pd-subgroups-nmf` |
| [`Figure3/bayesian-modelling-interactions/`](Figure3/bayesian-modelling-interactions) | Fig. 3 genetic-interaction model | `pd-subgroups-bayes` |
| [`Figure3/jaccard/`](Figure3/jaccard) | Fig. 3g | `pd-subgroups-r` |
| [`Figure4/`](Figure4) | Fig. 4 statistics | `pd-subgroups-r` |
| [`Parkinsonism_gene_expression_flybrain_body/`](Parkinsonism_gene_expression_flybrain_body) | Suppl. Fig. 11 (notebook named `FigureS6`) | `pd-subgroups-scanpy` |
| [`envs/`](envs) | conda environment files | |
| [`data/`](data) | raw data placeholder (`data/raw/`), cache | |

Run a single script by hand from its own folder, e.g.
`cd Figure3/jaccard && mamba run -n pd-subgroups-r Rscript Jaccard.R`; the Makefile only adds
the environment variables `PD_DATA_RAW`, `PD_ETHOSCOPE_ROOT`, `PD_ETHOSCOPE_CACHE`,
`PD_FIGURES`, `PD_BATCHES`, `PD_SEED`, `PD_BAYES_RUN` (all optional; scripts default to
`data/raw`, `data/cache` and a local output folder).

## Software

| Environment | File | Contents |
|---|---|---|
| `pd-subgroups-r` | [`envs/r.yml`](envs/r.yml) + [`envs/r-github.R`](envs/r-github.R) | R 4.4.1, data.table, ggplot2, pheatmap, ggbiplot, … and the rethomics packages `behavr`, `scopr`, `sleepr`, `ggetho` ([shaliulab](https://github.com/shaliulab) forks, pinned commits). [`envs/R42-reference-packages.tsv`](envs/R42-reference-packages.tsv) lists the package versions of the environment in which the published features were recomputed. |
| `pd-subgroups-nmf` | [`envs/nmf.yml`](envs/nmf.yml) | Python 3.9, versions pinned from `nmf_analysis/poetry.lock`, plus the [`nmf_missing` fork of scikit-learn](https://github.com/scikit-learn/scikit-learn/pull/8474) (TomDLT, commit 4269109), built with GCC 12 |
| `pd-subgroups-bayes` | [`envs/bayes.yml`](envs/bayes.yml) | Python 3.13.7, PyMC 5.25.1, pymc-extras 0.5.0, ArviZ 0.22.0: the exact `pip freeze` of the run ([`env_capture_20251223_103745/`](Figure3/bayesian-modelling-interactions/env_capture_20251223_103745)) |
| `pd-subgroups-scanpy` | [`envs/scanpy.yml`](envs/scanpy.yml) (+ explicit [`scanpy-linux-64.lock`](envs/scanpy-linux-64.lock)) | Python 3.10, scanpy 1.9.6, anndata 0.8.0 |

> The scopr (`583204b`) and sleepr (`d9ca462`) commits pinned in `envs/r-github.R` contain
> the edits used on the analysis workstation for the published features (scopr
> `time_system` argument, sleepr `velocity_detector.R`). `envs/r-github.R` installs with
> `git clone` (no GitHub API token needed) and checks that `packageDescription(pkg)$RemoteSha`
> equals the pinned commit. In an env built from scratch this way, `make features BATCHES=0082`
> reproduces the workstation's features for that batch exactly.

## Data

* **Shipped derived tables** (enough for `make figures`): `clustering/*.csv`,
  `clustering/pdfKO/*.csv`, `sleep-trace-plot/output/plot_data_summ.csv`,
  `nmf_analysis/data/{meta.csv,meta_train.csv,ToSleepVector_aggregated.csv.xz}` (the 4246 flies of
  `extract-sleep-features/output/2026_kaempf_metadata_pub_v2.csv`, written by `cleanup/cleanup.R`),
  `Figure3/bayesian-modelling-interactions/processed/*`; metadata of the flies in
  `extract-sleep-features/metadata/` and `sleep-trace-plot/metadata/`.
* **Raw data** (tier 2): ethoscope databases (254 GB), raw ERG tables, single-cell atlases.
  They go to `data/raw/`; the layout is in [`data/README.md`](data/README.md). They are not
  yet deposited: `make get_data` prints where to put them. The article's Source Data file
  contains the values plotted in the figures.

## License

The code in this repository is released under the [MIT License](LICENSE).

## How to cite

If you use this code, please cite the article above. The code is archived on
Zenodo: https://doi.org/10.5281/zenodo.18032709. Citation metadata is provided in
[`CITATION.cff`](CITATION.cff) (GitHub: *"Cite this repository"*).

# drosophila-parkinsonism-subgroups

<!-- Zenodo DOI badge: replace XXXXXXX after the first release is archived -->
<!-- [![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.XXXXXXX.svg)](https://doi.org/10.5281/zenodo.XXXXXXX) -->
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)

Analysis code for:

> Kaempf, N., Valadas, J. S., Robberechts, P., Schoovaerts, N., Praschberger, R., Ortega, A., *et al.*
> **Behavioral screening defines the molecular Parkinsonism-related subgroups in *Drosophila*.**
> *Nature Communications* **17**, 3761 (2026). https://doi.org/10.1038/s41467-026-70303-8

This repository contains the scripts and notebooks used to compute the sleep
features of the PD-gene mutant collection, cluster the mutants into subgroups,
model genetic interactions, and produce the related figures.

## Repository layout

| Folder / file | Figure(s) | Language | Environment |
|---|---|---|---|
| [`Figure2_and_related_suppl/extract-sleep-features/`](Figure2_and_related_suppl/extract-sleep-features) | Fig. 2 and related supplementary figures: per-fly sleep features from ethoscope recordings (`main.R`, `library.R`), sleep traces (`analyse_plot_data.R`, `plot_data.R`) | R 3.6.1 | [`environments/R`](environments/R) |
| [`Figure2_and_related_suppl/hierarchical clustering and PCA.R`](Figure2_and_related_suppl/hierarchical%20clustering%20and%20PCA.R) | Fig. 2: hierarchical clustering heatmap and PCA of the sleep features | R | [`environments/R`](environments/R) |
| [`Figure2_and_related_suppl/nmf_analysis/`](Figure2_and_related_suppl/nmf_analysis) | Fig. 2-related: non-negative matrix factorization (NMF) of sleep profiles | Python 3.9 | [`environments/nmf`](environments/nmf) |
| [`Figure3/bayesian-modelling-interactions/`](Figure3/bayesian-modelling-interactions) | Fig. 3: Bayesian modelling of genetic interactions (ERG depolarization) | Python 3.13 (PyMC) | [`environments/bayesian`](environments/bayesian) |
| [`Figure3/Jaccard.R`](Figure3/Jaccard.R) | Fig. 3: Jaccard similarity between sleep-defined and genetic-interaction-defined groups | R (base only) | any R / [`environments/R`](environments/R) |
| [`Figure4/Fishers exact test for Q10 R55.R`](Figure4/Fishers%20exact%20test%20for%20Q10%20R55.R) | Fig. 4: Fisher's exact test of best rescue treatment (Q10 vs R55) per subgroup | R (base only) | any R / [`environments/R`](environments/R) |
| [`Parkinsonism_gene_expression_flybrain_body/FigureS6.ipynb`](Parkinsonism_gene_expression_flybrain_body) | Supplementary Fig. 6: expression of PD genes in fly brain and body single-cell atlases | Python 3.10 (scanpy 1.9) | [`environments/scanpy`](environments/scanpy) |
| [`environments/`](environments) | Machine-readable definitions of every computational environment (Dockerfiles, `requirements.txt`, conda `environment.yml`, R install script) | | |

Sub-folders with their own instructions:
[`extract-sleep-features/README.md`](Figure2_and_related_suppl/extract-sleep-features/README.md),
[`nmf_analysis/README.md`](Figure2_and_related_suppl/nmf_analysis/README.md).

## Computational environments

The analyses were run with four different software stacks, so each one has
its own environment. Each environment can be rebuilt either as a Docker image
(recommended, fully self-contained) or natively.

All Docker images are built **from the repository root** and expect the
repository to be mounted at `/work` when run.

### 1. R 3.6.1 + rethomics: sleep features, sleep plots, clustering/PCA, Jaccard, Fisher test

Uses the official R 3.6.1 binary on Ubuntu 20.04, CRAN packages from a dated
[Posit Package Manager](https://packagemanager.posit.co) snapshot
(2022-10-14; e.g. ggplot2 3.3.6, data.table 1.14.2), and the
[rethomics](https://rethomics.github.io) packages `behavr`, `scopr`, `sleepr`
(forks in [shaliulab](https://github.com/shaliulab)) and `ggetho` pinned to exact commits.

```sh
docker build -f environments/R/Dockerfile -t pd-subgroups-r .
docker run --rm -it -v "$PWD":/work -w /work/Figure2_and_related_suppl/extract-sleep-features pd-subgroups-r Rscript main.R
```

Without Docker: install R 3.6.1 and run `Rscript environments/R/install_packages.R`.

### 2. NMF analysis (Python 3.9)

Pinned dependencies exported from `poetry.lock`
([`nmf_analysis/requirements.txt`](Figure2_and_related_suppl/nmf_analysis/requirements.txt))
plus the [`nmf_missing` fork of scikit-learn](https://github.com/scikit-learn/scikit-learn/pull/8474)
(NMF with missing values), compiled from a fixed commit.

```sh
docker build -f environments/nmf/Dockerfile -t pd-subgroups-nmf .
docker run --rm -it -p 8888:8888 -v "$PWD":/work -w /work pd-subgroups-nmf   # Jupyter on :8888
```

Without Docker: see [`nmf_analysis/README.md`](Figure2_and_related_suppl/nmf_analysis/README.md).

### 3. Bayesian genetic-interaction modelling (Python 3.13, PyMC 5.25)

[`environments/bayesian/requirements.txt`](environments/bayesian/requirements.txt)
is the exact `pip freeze` of the environment used to produce the published
results (captured on 2025-12-23 with
[`document-environment.py`](Figure3/bayesian-modelling-interactions/document-environment.py);
full capture in [`env_capture_20251223_103745/`](Figure3/bayesian-modelling-interactions/env_capture_20251223_103745)).

```sh
docker build -f environments/bayesian/Dockerfile -t pd-subgroups-bayesian .
docker run --rm -it -v "$PWD":/work -w /work/Figure3/bayesian-modelling-interactions pd-subgroups-bayesian python run.py
```

Or with conda: `conda env create -f environments/bayesian/environment.yml`.

### 4. Single-cell gene expression, Supplementary Fig. 6 (Python 3.10, scanpy 1.9)

```sh
conda env create -f environments/scanpy/environment.yml
# exact, fully resolved alternative (linux-64):
conda create -n pd-subgroups-scanpy --file environments/scanpy/conda-linux-64.lock
```

The original environment for this notebook was not exported. The pinned versions
were reconstructed from fingerprints in the notebook's saved outputs (Python 3.10.9,
anndata 0.8.0, pandas ≥ 2.1, matplotlib ≥ 3.8; see the comments in
[`environment.yml`](environments/scanpy/environment.yml)) and checked to run every
scanpy/anndata function the notebook uses. Note that although the original kernel
was named `scanpy_1.9.1`, scanpy 1.9.1 cannot be imported together with pandas ≥ 2,
so the latest 1.9.x release (1.9.6) is used.

## Data

Small, derived input tables are included in the repository, e.g.
`Figure2_and_related_suppl/scale_sleep5.csv`,
`Figure2_and_related_suppl/summary_results_PDcollection_stats.csv` and
`Figure2_and_related_suppl/extract-sleep-features/2026_kaempf_sleep_features_small.csv`.
`Figure3/Jaccard.R` and `Figure4/Fishers exact test for Q10 R55.R` are fully self-contained.

The following inputs are **not** included in this repository:

* **Raw ethoscope recordings** (SQLite `.db` files) needed by
  `extract-sleep-features` and `nmf_analysis`. Their location is set in
  `extract-sleep-features/paths.txt` (`root,cache` columns) and
  `nmf_analysis/src/data/raw/`, respectively.
* **ERG genetic-interaction measurements** used by `Figure3/bayesian-modelling-interactions/run.py`:
  `raw/20250828_Raw_data.csv`, `raw/240627_list_gene_pairs.csv`, `raw/250911_list_correct_names.txt`.
* **Single-cell atlases** used by `FigureS6.ipynb`: the Fly Cell Atlas body
  10x dataset (`s_fca_biohub_body_10x.h5ad`, available from
  https://flycellatlas.org) and the annotated PD fly-brain atlas
  (`scRNA_PD_annotated.h5ad`).

Please refer to the *Data availability* statement of the article for where
these data can be obtained. Some scripts contain absolute paths from the
machines where they were originally run; adjust them to the location of your data.

## License

The code in this repository is released under the [MIT License](LICENSE).

## How to cite

If you use this code, please cite the article above. Citation metadata for the
software itself is provided in [`CITATION.cff`](CITATION.cff) (GitHub: *"Cite this repository"*).

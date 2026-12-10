# drosophila-parkinsonism-subgroups

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24502038.svg)](https://doi.org/10.5281/zenodo.24502038)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)

Analysis code for:

> Kaempf, N., Valadas, J. S., Robberechts, P., Schoovaerts, N., Praschberger, R., Ortega, A., *et al.*
> **Behavioral screening defines the molecular Parkinsonism-related subgroups in *Drosophila*.**
> *Nature Communications* **17**, 3761 (2026). https://doi.org/10.1038/s41467-026-70303-8

This repository contains the scripts and notebooks used to compute the sleep
features of the PD-gene mutant collection, cluster the mutants into subgroups,
model genetic interactions, and produce the related figures.

## Repository layout

| Folder / file | Figure(s) | Language |
|---|---|---|
| [`Figure2_and_related_suppl/extract-sleep-features/`](Figure2_and_related_suppl/extract-sleep-features) | Fig. 2 and related supplementary figures: per-fly sleep features from ethoscope recordings (`main.R`, `library.R`), sleep traces (`analyse_plot_data.R`, `plot_data.R`) | R 3.6.1 |
| [`Figure2_and_related_suppl/hierarchical clustering and PCA.R`](Figure2_and_related_suppl/hierarchical%20clustering%20and%20PCA.R) | Fig. 2: hierarchical clustering heatmap and PCA of the sleep features | R |
| [`Figure2_and_related_suppl/nmf_analysis/`](Figure2_and_related_suppl/nmf_analysis) | Fig. 2-related: non-negative matrix factorization (NMF) of sleep profiles | Python 3.9 |
| [`Figure3/bayesian-modelling-interactions/`](Figure3/bayesian-modelling-interactions) | Fig. 3: Bayesian modelling of genetic interactions (ERG depolarization) | Python 3.13 (PyMC) |
| [`Figure3/Jaccard.R`](Figure3/Jaccard.R) | Fig. 3: Jaccard similarity between sleep-defined and genetic-interaction-defined groups | R (base only) |
| [`Figure4/Fishers exact test for Q10 R55.R`](Figure4/Fishers%20exact%20test%20for%20Q10%20R55.R) | Fig. 4: Fisher's exact test of best rescue treatment (Q10 vs R55) per subgroup | R (base only) |
| [`Parkinsonism_gene_expression_flybrain_body/FigureS6.ipynb`](Parkinsonism_gene_expression_flybrain_body) | Supplementary Fig. 6: expression of PD genes in fly brain and body single-cell atlases | Python 3.10 (scanpy 1.9) |

Sub-folders with their own instructions:
[`extract-sleep-features/README.md`](Figure2_and_related_suppl/extract-sleep-features/README.md),
[`nmf_analysis/README.md`](Figure2_and_related_suppl/nmf_analysis/README.md).

## Software requirements

The analyses were run with four different software stacks:

| Analysis | Software | Installation notes |
|---|---|---|
| Sleep features, sleep plots (`extract-sleep-features/`) | R 3.6.1 with the [rethomics](https://rethomics.github.io) packages `behavr`, `scopr`, `sleepr` ([shaliulab](https://github.com/shaliulab) forks) and `ggetho` | [`extract-sleep-features/README.md`](Figure2_and_related_suppl/extract-sleep-features/README.md) |
| Clustering/PCA, Jaccard, Fisher test | R with `data.table`, `pheatmap`, `writexl`, `ggplot2`, `ggbiplot`, `corrplot` (Jaccard and Fisher test: base R only) | |
| NMF (`nmf_analysis/`) | Python 3.9, Poetry (`pyproject.toml` / `poetry.lock`) and the [`nmf_missing` fork of scikit-learn](https://github.com/scikit-learn/scikit-learn/pull/8474) | [`nmf_analysis/README.md`](Figure2_and_related_suppl/nmf_analysis/README.md) |
| Bayesian genetic-interaction modelling | Python 3.13.7, PyMC 5.25.1, pymc-extras 0.5.0, ArviZ 0.22.0 | exact `pip freeze`: [`env_capture_20251223_103745/pip_freeze.txt`](Figure3/bayesian-modelling-interactions/env_capture_20251223_103745/pip_freeze.txt) |
| Supplementary Fig. 6 | Python 3.10, scanpy, anndata | |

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

If you use this code, please cite the article above. The code is archived on
Zenodo: https://doi.org/10.5281/zenodo.18032709. Citation metadata is provided in
[`CITATION.cff`](CITATION.cff) (GitHub: *"Cite this repository"*).

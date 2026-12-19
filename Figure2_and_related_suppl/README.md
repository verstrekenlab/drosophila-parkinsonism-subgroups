# Figure 2 and related supplementary figures

Normally run through the top-level Makefile (`make fig2`, `make features`, `make traces-data`,
`make nmf`); see the top-level README for the panel-to-script table.

| Folder | What it does | Inputs | Outputs |
|---|---|---|---|
| `extract-sleep-features/` | `Rscript main.R`: per-fly sleep features from the ethoscope databases | `metadata/`, databases in `data/raw/ethoscope_results` (`paths.txt` or `PD_ETHOSCOPE_ROOT`) | `output/2026_kaempf_sleep_features.csv`, `output/2026_kaempf_missing_flies.csv`, `output/per_batch/` |
| `sleep-trace-plot/` | `analyse_plot_data.R` (databases → `output/plot_data_summ.csv`, shipped) then `plot_data.R` (Fig. 2b/f/g) | `metadata/metadata_*.csv`, databases | `output/plot_data*.csv`, `figures/Figure2/Fig2b_f_g_sleep_traces.*` |
| `clustering/` | Hierarchical clustering (Fig. 2e) and PCA (Suppl. Fig. 8) of the per-genotype sleep parameters; `pdfKO/`: the same including pdf KO (Suppl. Fig. 10b) | `scale_sleep5.csv`, `summary_results_PDcollection_stats.csv`, `pdfKO/*.csv` | `figures/Figure2/`, `figures/SuppFig10/` |
| `nmf_analysis/` | NMF of the per-fly sleep vectors (Fig. 2c/d), see its README | `data/meta.csv`, `data/ToSleepVector_aggregated.csv.gz` (shipped) or the databases | `models/`, `results/`, `figures/Figure2/` |

Run each script from inside its own folder.

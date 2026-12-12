# Figure 2 and related supplementary figures

| Folder | What it does | Inputs | Outputs |
|---|---|---|---|
| `extract-sleep-features/` | `Rscript main.R`: per-fly sleep features from the ethoscope databases | `metadata/`, `paths.txt` | `output/2026_kaempf_sleep_features.csv`, `output/2026_kaempf_missing_flies.csv` |
| `sleep-trace-plot/` | `analyse_plot_data.R` then `plot_data.R`: average sleep trace of the control flies per metadata group | `metadata/`, `paths.txt` | `output/plot_data*.csv`, `output/plot.{png,svg}` |
| `clustering/` | Hierarchical clustering and PCA of the per-genotype sleep parameters | `scale_sleep5.csv`, `summary_results_PDcollection_stats.csv` | heatmap, PCA plots, combined `.xlsx` |
| `nmf_analysis/` | NMF analysis (Python, see its README) | | |

Run each script from inside its own folder.

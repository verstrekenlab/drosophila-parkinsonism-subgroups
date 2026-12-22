# Figure 3

| Folder | What it does |
|---|---|
| `bayesian-modelling-interactions/` | Bayesian model of genetic interactions (current run: 2025-09-17). `run.py` reads the raw ERG tables from `data/raw/erg/` (`PD_DATA_RAW`), writes `processed/` and one model per gene pair to `models/<run>_models/`; `summarise_models.py` (computation cells of `2025-09-17_Bayesian-modelling_view.ipynb`) writes `processed/<run>_output.csv` (`make bayes`); `make_figures.py` (plotting cells) makes the figures from it (`make fig3`), including the Fig. 3f clustered heatmap of the signed GI strength (observed - expected), whose two clusters are the GI1/GI2 groups of `jaccard/`. The `processed/` tables of the 2025-09-17 run are shipped. |
| `jaccard/` | Jaccard similarity between the sleep-based subgroups and the genetic-interaction trees (`Jaccard.R`), plus the permutation test (`make_gi_sleep_database.R` writes `database.json`, `shuffle_gi.R` reads it; seed `PD_SEED`). |

Run each script from inside its own folder.

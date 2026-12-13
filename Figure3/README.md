# Figure 3

| Folder | What it does |
|---|---|
| `bayesian-modelling-interactions/` | Bayesian model of genetic interactions (current run: 2025-09-17). `run.py` (or `2025-09-17_Bayesian-modelling_run.ipynb`) reads `raw/`, writes `processed/` and one model per gene pair to `models/`; `2025-09-17_Bayesian-modelling_view.ipynb` reads them and writes `processed/*_output.csv`, `processed/*_95hdi.csv` and `figures/`. `archive_2024/` keeps the 2024 runs (raw data, outputs, notebooks, figures). |
| `jaccard/` | Jaccard similarity between the sleep-based subgroups and the genetic-interaction trees (`Jaccard.R`), plus the shuffle test (`make_gi_sleep_database.R` writes `database.json`, `shuffle_gi.R` reads it) and the 2024 notebooks. |

Run each script from inside its own folder.

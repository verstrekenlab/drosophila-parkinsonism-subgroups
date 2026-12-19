# Raw data (needed only for the tier-2 targets)

`make figures` does **not** need anything in this folder: it uses the derived tables
shipped with the repository. The tier-2 targets (`make features`, `make traces-data`,
`make nmf`, `make bayes`, `make scrna`) read the raw data from `data/raw/`, laid out as below.
Another location can be used with `make <target> DATA_RAW=/path/to/raw` (or a symlink).

> **Hosting of the raw data is not decided yet.** `make get_data` (scripts/get_data.sh)
> currently only prints these instructions; it will download the data once it is deposited.

```
data/raw/
├── ethoscope_results/                       # 254 GB, 384 SQLite files; Figure 2 + related suppl. figures
│   ├── ID0061/
│   │   └── <machine_id>/<machine_name>/<YYYY-MM-DD_HH-MM-SS>/<YYYY-MM-DD_HH-MM-SS>_<machine_id>.db
│   │       e.g. 102bbd42625f433eb4bd2b44f811738e/ETHOSCOPE_PV_02/2020-03-12_16-00-01/
│   │            2020-03-12_16-00-01_102bbd42625f433eb4bd2b44f811738e.db
│   ├── ID0062/ ... ID0094/, ID0121/ ... ID0125/, ID0130/ ... ID0133/, ID0181/ ... ID0183/
│   └── ID0180_4dQ10/                         # in the publication copy; not used by any figure
├── erg/                                      # Figure 3 (Bayesian genetic-interaction model)
│   ├── 20250828_Raw_data.csv                 # ERG depolarisation per fly (344 kB)
│   ├── 240627_list_gene_pairs.csv            # single mutants A, B and double mutant per pair
│   └── 250911_list_correct_names.txt         # genotype names used in the figures
└── scrna/                                    # Supplementary Fig. 11 (notebook FigureS6.ipynb)
    ├── scRNA_PD_annotated.h5ad               # annotated PD fly-brain atlas (Pech, Janssens et al.)
    └── s_fca_biohub_body_10x.h5ad            # Fly Cell Atlas, body, 10x (https://flycellatlas.org)
```

`ethoscope_results/` is the publication copy of the ethoscope database
(`ethoscope_results_pub` on the analysis workstation): one folder per experiment
batch (`ID*`), with the standard ethoscope layout below it. Which fly is in which
database file is described by
`Figure2_and_related_suppl/extract-sleep-features/metadata/metadata_combined_KO_with_ID0082-86.csv`
(columns `ID`, `machine_name`, `date`, `region_id`).

`data/cache/` is created by the R scripts (scopr cache of the annotated ethoscope data).

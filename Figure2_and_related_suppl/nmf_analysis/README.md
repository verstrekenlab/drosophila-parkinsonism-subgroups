# NMF Analysis

This directory contains the code to reproduce the NMF analysis of sleep
behavior.

## With the top-level Makefile (recommended)

* `make env-nmf` creates the `pd-subgroups-nmf` environment (`envs/nmf.yml`) and builds the
  scikit-learn `nmf_missing` fork.
* `make fig2` trains the 5-component model on the shipped per-fly sleep vectors
  (`data/ToSleepVector_aggregated.csv.xz`) of the flies in `data/meta_train.csv`, applies it to
  the flies in `data/meta.csv` and makes Fig. 2c/d (`scripts/train_models.py`,
  `scripts/apply_model.py`).
* `make nmf` rebuilds both fly lists (`scripts/make_meta.py`, `scripts/make_meta_train.py`) and
  regenerates the per-fly vectors from the ethoscope databases in `data/raw/ethoscope_results`
  (`scripts/generate_vector.py` with GNU parallel, `scripts/pack_vectors.py`).

### Which flies, in which order: reproducing the published NMF

The NMF fit depends on the order of the flies (random initialisation per column, see
[ORDER_SENSITIVITY.md](ORDER_SENSITIVITY.md)), so the training set is fixed to the one of the paper:

* `data/meta_train.csv` (3923 flies) is the training set of the published model:
  `scripts/make_meta_train.py` takes it from the published per-fly table
  (`clustering/pdfKO/ToSleepVector_aggregated_5c_all_pdf.csv`, a copy of
  `_revision_pdfKO/ToSleepVector_aggregated_5c_all_pdf.csv`), in the same order (the order of
  the original metadata), without the 71 pdf KO flies appended at its end (they were added
  later by applying the model, not used for training). It includes 92 `;;park[KO]` flies and
  114 other flies without sleep features (87 `;Dj-1a[KO];Dj-1b[KO]` flies of ID0123-0125 that
  were missing from the metadata by mistake and have been added back, and the 20 flies of
  ID0067 ETHOSCOPE_PV_13, among others).
* `data/meta.csv` (4246 flies) is the publication fly set,
  `extract-sleep-features/output/2026_kaempf_metadata_pub_v2.csv` (`cleanup/cleanup.R`): the 4040
  flies of the sleep features plus the 206 other training flies (column `kept_for`). The model
  is applied to all of them. `ethoscope_results_pub` holds exactly these flies, so all vectors
  can be regenerated from it (checked: the 206 restored flies give byte-identical vectors from
  `ethoscope_results` and from `ethoscope_results_pub`).

How close the result is to the paper (`make fig2-nmf`, 14 min):

| | this repository vs. the paper |
|---|---|
| per-fly components, 3994 flies of the published table | r = 0.995-0.997 per component (same component order) |
| per-fly cluster (dominant component) | 99.5% of flies the same (ARI 0.987) |
| per-genotype scaled mean components vs. `clustering/scale_sleep5.csv` | r >= 0.9987 per component, max abs. difference 0.21 |
| A/B split of the genotypes (Fig. 2e clustering, k = 2) | identical |

The match is not exact because our per-fly vectors differ slightly from the ones the paper used
(most visibly for the ID0082-0086 flies): even the components implied by the published table give
99.0% of the flies in the same cluster on our vectors. With other training sets or orders the
match is worse, e.g. the 4040 sleep-feature flies sorted: 91% of flies in the same cluster and
VAC14 and VhaM8.9 in the other subgroup (see ORDER_SENSITIVITY.md).

The shipped `data/ToSleepVector_aggregated.csv.xz` (10.6 MB, xz-compressed CSV, one column per
fly) holds the vectors of the 4246 flies of `data/meta.csv`. If some flies get no vector,
`pack_vectors.py` lists them in `data/ToSleepVector_aggregated_missing_flies.csv`.

Generating the vectors is limited by disk reads; on a USB drive, prefetching each
database (`cat file.db > /dev/null`) before running its flies in parallel took 1 h 35 min for
the databases (plus about 40 min for a first batch of 493 flies), 1.9 GB RAM.
`generate_vector.py --date` picks the database of that date when a machine folder holds
several (ID0130-ID0133 also contain a database of another date).

The manual steps below are the original instructions; `data/`, `models/`, `results/` and
`logs/` are relative to this folder (`nmf_analysis/`), and the databases are read from
`$PD_ETHOSCOPE_ROOT` (default `data/raw`).

## Setup

### Dev Environment

You need Python 3.9+ and [Poetry](https://python-poetry.org/) for dependency management.

Next, you can install the `nmf-analysis` package with the following command:

```sh
poetry env use python3.9
poetry install
```

### Install SKlearn

We need [a custom version of scikit-learn](https://github.com/scikit-learn/scikit-learn/pull/8474) that
supports NMF with missing values. Install with:

```sh
mkdir lib
git clone -b nmf_missing git@github.com:TomDLT/scikit-learn.git
cd scikit-learn
pip install "numpy<2.0" scipy cython
CC=gcc CXX=g++ pip install . --verbose --no-build-isolation --config-settings editable-verbose=true
```

## Analysis

First, you must define which experiments should be included in the NMF
analysis. Therefore, create a `meta.csv` file with the following structure.

```csv
ID,machine_name,date,reference_hour,region_id,status,genotype,background,control_genotype,age,sex,food,fly_no,replicate,Temperature,incubator,experiment_id
ID0181,ETHOSCOPE_PV_03,2025-07-03,8,1,OK,Park KO,w1118,True,1-5 days old,M,fly food,1,1,25,1,181
ID0181,ETHOSCOPE_PV_03,2025-07-03,8,2,OK,Park KO,w1118,True,1-5 days old,M,fly food,2,1,25,1,181
ID0181,ETHOSCOPE_PV_03,2025-07-03,8,3,OK,Park KO,w1118,True,1-5 days old,M,fly food,3,1,25,1,181
```

The raw data for these experiments should be stored in `data/raw`.
Next, the following command can be used to transform the raw data to their
vector representation:

```sh
parallel --bar --header : --colsep ',' python scripts/generate_vector.py --experiment_id={experiment_id} --machine_name={machine_name} --region_id={region_id} --reference_hour={reference_hour} :::: meta.csv
```

The vector representations will be stored in `data/transformed`.

Now, you can train an NMF model with

```sh
python scripts/train_models.py --behavior='ToSleepVector_aggregated' --smoothing_sigma=5 --nb_components=5
```

An example analysis of the resulting NMF components can be found in the
following notebook: [notebooks/nmf-analysis.ipynb](notebooks/nmf-analysis.ipynb)

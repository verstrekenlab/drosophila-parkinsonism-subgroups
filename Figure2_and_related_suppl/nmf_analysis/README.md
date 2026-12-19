# NMF Analysis

This directory contains the code to reproduce the NMF analysis of sleep
behavior.

## With the top-level Makefile (recommended)

* `make env-nmf` creates the `pd-subgroups-nmf` environment (`envs/nmf.yml`) and builds the
  scikit-learn `nmf_missing` fork.
* `make fig2` trains the 5-component model on the shipped per-fly sleep vectors
  (`data/ToSleepVector_aggregated.csv.xz`, flies in `data/meta.csv`) and makes Fig. 2c/d
  (`scripts/train_models.py`, `scripts/apply_model.py`).
* `make nmf` regenerates the per-fly vectors from the ethoscope databases in
  `data/raw/ethoscope_results` (`scripts/make_meta.py`, `scripts/generate_vector.py` with GNU
  parallel, `scripts/pack_vectors.py`).

`data/meta.csv` lists the 4040 flies of the publication. `scripts/make_meta.py` builds it from
`extract-sleep-features/output/2026_kaempf_metadata_pub.csv`, which is written by
`cleanup/cleanup.R` and shipped. The flies of the original metadata that are not in this list
were left out on purpose:
* park KO (genotypes `Park KO` and `;;park[KO]`);
* flies without sleep features (database not found, ID0067, too sparse tracking, ...).

The publication copy of the databases (`ethoscope_results_pub`) only holds these 4040 flies:
`cleanup.R` removed the ROI tables of the other flies, and the recordings without any kept fly.
The shipped `data/ToSleepVector_aggregated.csv.xz` (10 MB, xz-compressed CSV, one column per
fly) holds the vectors of all 4040 flies. It was generated from `ethoscope_results_pub`.
If some flies get no vector, `pack_vectors.py` lists them in
`data/ToSleepVector_aggregated_missing_flies.csv`.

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

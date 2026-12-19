Kaempf et al 2026
=============================

This repository contains the R code required to obtain the sleep features computed from the PD-collection of flies


## How to run

```
Rscript main.R
```

## What is produced

Inputs: `metadata/metadata_combined_KO_with_ID0082-86.csv` (which flies to load) and `paths.txt` (where the ethoscope databases and the cache live; default `../../data/raw/ethoscope_results` and `../../data/cache`, overridden by the environment variables `PD_ETHOSCOPE_ROOT` and `PD_ETHOSCOPE_CACHE`; `PD_BATCHES="0082 0084"` restricts the run to some batches). From the repository root: `make features`.

Per-batch tables and QC plots are written to `output/per_batch/` (`PD_BATCH_OUTPUT_DIR`).

`output/2026_kaempf_missing_flies.csv` lists the metadata of flies (status OK) whose ethoscope database could not be found; they are left out of the features table.

The file `output/2026_kaempf_sleep_features.csv` contains for every fly (one fly per row) all the relevant sleep features (one feature per column)

Details of the columns:
id,genotype,sleep_fraction_day,sleep_fraction_night,latency_to_longest_bout_night,mean_bout_length_night,n_bouts_night,morning_anticipation,velocity_if_awake,total_distance

* `id`: Fly identifier (unique to each fly)
* `genotype`
* `sleep_fraction_day`: Fraction of the Light phase spent sleeping (average over 5 days)
* `sleep_fraction_night`: Fraction of the Dark phase spent sleeping (average over 5 days)
* `latency_to_longest_bout_night`: Average time taken to enter the longest sleep bout after transitioning to the D phase, in minutes
* `mean_bout_length_night`: Average sleep bout duration in minutes in the D phase
* `n_bouts_night`: Average number of sleep bouts in the D phase
* `morning_anticipation`: Preference index for movement in the last 3 hours before the DL transition vs the 3 hours before that.
* `velocity_if_awake`: mean max velocity (maximum distance travelled between two contiguous frames) while awake. A max velocity is computed for every fly and block of 10 seconds
 * `total_distance`: Longitude of the path walked by the animal in the average day (average over 4 days), in meters (meters / day)
# How to install

## 1. Download this repository
Download main.R and library.R and put them in the same folder

## 2. Install R 3.6.1
This analysis might also work with R4, but we haven't tested it.

## 3. Install dependencies whose last version does not support R3.6.1
As of 2025, some packages cannot be installed anymore using `install.packages` because the standard R version is now R4.
You can still install them manually, like this: 

bash / cmd
```
# purrr (dependency of behavr)
git clone git@github.com:tidyverse/purrr
cd purrr
git checkout 6ac2ec2
R CMD INSTALL .
cd ..

# cpp11 (dependency of tzdb)
git clone git@github.com:r-lib/cpp11
cd cpp11
git checkout v0.4.3
R CMD INSTALL .
cd ..

# tzdb (dependency of scopr)
git clone git@github.com:r-lib/tzdb
cd tzdb
git checkout v0.3.0
R CMD INSTALL .
cd ..

# lattice (dependency of zoo -> scopr)
git clone git@github.com:deepayan/lattice
cd lattice
git checkout d425f4c9f141298dfb521ccb86907a4c3538158b
R CMD INSTALL .
cd ..

# rjson (dependency of scopr)
git clone git@github.com/alexcb/rjson
cd rjson/rjson
git checkout 7974ab7283b51095fbb89e68684078dc4536715a
R CMD INSTALL .
cd ../..

# ggplot2 (dependency of ggetho)
git clone git@github.com:tidyverse/ggplot2
cd ggplot2
git checkout v3.3.6
cd ggplot2
R CMD INSTALL .
cd ..
```

## 4. Install rethomics

R
```
install.packages("data.table")
```

bash / cmd
```
git clone git@github.com:shaliulab/behavr@deployment
git clone git@github.com:shaliulab/scopr@pd_paper
git clone git@github.com:shaliulab/sleepr@deployment

R CMD INSTALL behavr
R CMD INSTALL scopr
R CMD INSTALL sleepr
```
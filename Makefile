# Rebuild the figures of Kaempf et al., Nature Communications 2026
# (https://doi.org/10.1038/s41467-026-70303-8). See README.md.
#
#   make envs        create the 4 conda/mamba environments (once, ~30-60 min)
#   make figures     tier 1: every figure that can be made from the derived tables
#                    shipped in this repository (minutes, no raw data needed)
#   make get_data    tier 2: download the raw data into data/raw/ (placeholder for now)
#   make features    tier 2: per-fly sleep features from the ethoscope databases (~6.5 h)
#   make traces-data tier 2: sleep traces (input of the Fig. 2 trace plots) from the databases
#   make nmf         tier 2: per-fly NMF sleep vectors from the databases (hours)
#   make bayes       tier 2: Bayesian genetic-interaction models from the raw ERG table
#   make scrna       tier 2: Supplementary Fig. 11 from the single-cell atlases
#   make raw         all tier-2 targets, then `make figures`
#
# Configuration (override on the command line, e.g. `make features DATA_RAW=/data/kaempf`):
DATA_RAW  ?= $(CURDIR)/data/raw
CACHE     ?= $(CURDIR)/data/cache
FIGURES   ?= $(CURDIR)/figures
CONDA     ?= $(shell command -v mamba >/dev/null 2>&1 && echo mamba || echo conda)
# Restrict tier-2 ethoscope steps to some ID batches, e.g. BATCHES="0082 0084" (default: all)
BATCHES   ?=
# Seed of the Jaccard permutation test (Fig. 3g)
SEED      ?= 2024
# Name of the Bayesian model run (models/<run>_models, processed/<run>_output.csv); paper: 2025-09-17
BAYES_RUN ?= 2025-09-17

ENV_R     := pd-subgroups-r
ENV_NMF   := pd-subgroups-nmf
ENV_BAYES := pd-subgroups-bayes
ENV_SC    := pd-subgroups-scanpy
RUN        = $(CONDA) run --no-capture-output -n
# create the environment, or update it if it already exists
MKENV      = if $(CONDA) env list | grep -q "^$(1) "; then $(CONDA) env update -n $(1) -f $(2); else $(CONDA) env create -n $(1) -f $(2); fi

export PD_DATA_RAW        := $(DATA_RAW)
export PD_ETHOSCOPE_ROOT  := $(DATA_RAW)/ethoscope_results
export PD_ETHOSCOPE_CACHE := $(CACHE)
export PD_FIGURES         := $(FIGURES)
export PD_BATCHES         := $(BATCHES)
export PD_SEED            := $(SEED)
export PD_BAYES_RUN       := $(BAYES_RUN)
# keep packages of the user's ~/.local (Python) and ~/R (R) out of the environments
export PYTHONNOUSERSITE   := 1
export R_LIBS_USER        := NULL

F2   := Figure2_and_related_suppl
F3B  := Figure3/bayesian-modelling-interactions
NMF  := $(F2)/nmf_analysis
SKLEARN_FORK := scikit-learn @ git+https://github.com/TomDLT/scikit-learn.git@4269109c973feec98ecb86bf5611ddf312ba6c2a

.PHONY: help envs env-r env-nmf env-bayes env-scanpy figures fig2 fig2-nmf fig3 fig4 \
        get_data features traces-data nmf bayes scrna raw clean

help:
	@sed -n '1,14p' Makefile | sed 's/^# \{0,1\}//'

## ---------------------------------------------------------------- environments
envs: env-r env-nmf env-bayes env-scanpy

env-r:
	$(call MKENV,$(ENV_R),envs/r.yml)
	$(RUN) $(ENV_R) Rscript envs/r-github.R

env-nmf:
	$(call MKENV,$(ENV_NMF),envs/nmf.yml)
	$(RUN) $(ENV_NMF) pip install --no-build-isolation "$(SKLEARN_FORK)"

env-bayes:
	cd envs && $(call MKENV,$(ENV_BAYES),bayes.yml)

env-scanpy:
	$(call MKENV,$(ENV_SC),envs/scanpy.yml)

## ---------------------------------------------------------------- tier 1: figures
figures: fig2 fig3 fig4
	@echo "Figures written to $(FIGURES)/"

fig2: fig2-nmf
	mkdir -p $(FIGURES)/Figure2
	cd $(F2)/sleep-trace-plot && $(RUN) $(ENV_R) Rscript plot_data.R
	cd $(F2)/clustering && $(RUN) $(ENV_R) Rscript hierarchical_clustering_and_PCA.R
	cd $(F2)/clustering/pdfKO && $(RUN) $(ENV_R) Rscript scaling_pdfKO_with_PD_mutants.R \
	  && $(RUN) $(ENV_R) Rscript clustering_pdfKO.R

# NMF model (5 components) on the per-fly sleep vectors shipped in nmf_analysis/data/ -> Fig. 2c/d
fig2-nmf:
	mkdir -p $(FIGURES)/Figure2
	cd $(NMF) && PYTHONPATH=src $(RUN) $(ENV_NMF) python scripts/train_models.py \
	  --behavior=ToSleepVector_aggregated --smoothing_sigma=5 --nb_components=5
	cd $(NMF) && PYTHONPATH=src $(RUN) $(ENV_NMF) python scripts/apply_model.py \
	  --behavior=ToSleepVector_aggregated --smoothing_sigma=5 --nb_components=5

fig3:
	mkdir -p $(FIGURES)/Figure3
	cd $(F3B) && $(RUN) $(ENV_BAYES) python make_figures.py
	cd Figure3/jaccard && $(RUN) $(ENV_R) Rscript Jaccard.R > $(FIGURES)/Figure3/Fig3g_jaccard.txt
	cd Figure3/jaccard && $(RUN) $(ENV_R) Rscript make_gi_sleep_database.R \
	  && $(RUN) $(ENV_R) Rscript shuffle_gi.R > $(FIGURES)/Figure3/Fig3g_jaccard_permutation_test.txt
	@cat $(FIGURES)/Figure3/Fig3g_jaccard.txt $(FIGURES)/Figure3/Fig3g_jaccard_permutation_test.txt

fig4:
	mkdir -p $(FIGURES)/Figure4
	cd Figure4 && $(RUN) $(ENV_R) Rscript "Fishers exact test for Q10 R55.R" > $(FIGURES)/Figure4/Fisher_test_Q10_R55.txt
	@cat $(FIGURES)/Figure4/Fisher_test_Q10_R55.txt

## ---------------------------------------------------------------- tier 2: from raw data
get_data:
	@bash scripts/get_data.sh "$(DATA_RAW)"

# Per-fly sleep features -> Figure2_and_related_suppl/extract-sleep-features/output/
features:
	mkdir -p $(CACHE)
	cd $(F2)/extract-sleep-features && $(RUN) $(ENV_R) Rscript main.R

# Sleep traces -> sleep-trace-plot/output/plot_data_summ.csv (used by `make fig2`)
traces-data:
	mkdir -p $(CACHE)
	cd $(F2)/sleep-trace-plot && $(RUN) $(ENV_R) Rscript analyse_plot_data.R

# NMF sleep vectors: one per fly from the ethoscope databases, packed into
# nmf_analysis/data/ToSleepVector_aggregated.csv.xz (used by `make fig2`). NMF_JOBS parallel jobs.
NMF_JOBS ?= 16
nmf:
	cd $(NMF) && PYTHONPATH=src $(RUN) $(ENV_NMF) python scripts/make_meta.py
	cd $(NMF) && PYTHONPATH=src $(RUN) $(ENV_NMF) python scripts/make_meta_train.py
	cd $(NMF) && PYTHONPATH=src $(RUN) $(ENV_NMF) parallel --jobs $(NMF_JOBS) --bar --header : --colsep ',' \
	  python scripts/generate_vector.py --experiment_id={experiment_id} --machine_name={machine_name} \
	  --region_id={region_id} --reference_hour={reference_hour} --date={date} :::: data/meta.csv \
	  > logs/generate_vectors.log 2>&1 || echo "some flies failed, see $(NMF)/logs/generate_vectors.log"
	cd $(NMF) && PYTHONPATH=src $(RUN) $(ENV_NMF) python scripts/pack_vectors.py --behavior=ToSleepVector_aggregated

# Bayesian models (one per gene pair) -> processed/*_output.csv (used by `make fig3`)
bayes:
	cd $(F3B) && $(RUN) $(ENV_BAYES) python run.py
	cd $(F3B) && $(RUN) $(ENV_BAYES) python summarise_models.py

# Supplementary Fig. 11 (notebook FigureS6.ipynb) from the single-cell atlases
scrna:
	mkdir -p $(FIGURES)/FigureS11
	cd Parkinsonism_gene_expression_flybrain_body && $(RUN) $(ENV_SC) python -m nbconvert \
	  --to notebook --execute --ExecutePreprocessor.kernel_name=python3 --ExecutePreprocessor.timeout=-1 FigureS6.ipynb --output-dir $(FIGURES)/FigureS11 --output FigureS6_executed.ipynb

raw: features traces-data nmf bayes scrna figures

clean:
	rm -rf $(FIGURES)

#!/usr/bin/env bash
# Download the raw data of Kaempf et al. 2026 into data/raw/ (tier 2 of the Makefile).
# PLACEHOLDER: the raw data are not deposited yet. Once they are, replace the body of
# this script with the download command(s), e.g.
#   curl -L -o "$DATA_RAW/erg.zip" https://zenodo.org/records/<id>/files/erg.zip && unzip ...
set -euo pipefail
DATA_RAW="${1:-$(dirname "$0")/../data/raw}"
cat <<MSG
The raw data of this repository are not available for download yet.
Put them in: $DATA_RAW
with the layout described in data/README.md:
  ethoscope_results/ID*/<machine_id>/<machine_name>/<date_time>/*.db   (254 GB)
  erg/20250828_Raw_data.csv, erg/240627_list_gene_pairs.csv, erg/250911_list_correct_names.txt
  scrna/scRNA_PD_annotated.h5ad, scrna/s_fca_biohub_body_10x.h5ad
or point the Makefile to another folder: make <target> DATA_RAW=/path/to/raw
\`make figures\` does not need any raw data.
MSG

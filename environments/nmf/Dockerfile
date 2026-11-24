# Python 3.9 environment for the NMF analysis (Figure2_and_related_suppl/nmf_analysis).
#
# Dependencies are pinned from nmf_analysis/poetry.lock, plus the
# TomDLT/scikit-learn `nmf_missing` fork (NMF with missing values) built from
# source at a fixed commit.
#
# Build (from the repository root):
#   docker build -f environments/nmf/Dockerfile -t pd-subgroups-nmf .
# Run (Jupyter on http://localhost:8888):
#   docker run --rm -it -p 8888:8888 -v "$PWD":/work -w /work pd-subgroups-nmf
# Or a shell:
#   docker run --rm -it -v "$PWD":/work -w /work/Figure2_and_related_suppl/nmf_analysis pd-subgroups-nmf bash

FROM python:3.9.23-bookworm

RUN apt-get update \
 && apt-get install -y --no-install-recommends parallel \
 && rm -rf /var/lib/apt/lists/*

ENV PIP_NO_CACHE_DIR=1 PIP_DISABLE_PIP_VERSION_CHECK=1

# 1. Pinned dependencies (exported from poetry.lock; scikit-learn excluded)
COPY Figure2_and_related_suppl/nmf_analysis/requirements.txt /tmp/requirements.txt
RUN pip install -r /tmp/requirements.txt

# 2. scikit-learn fork supporting NMF with missing values (1.3.dev0)
#    https://github.com/scikit-learn/scikit-learn/pull/8474
ARG SKLEARN_FORK_COMMIT=4269109c973feec98ecb86bf5611ddf312ba6c2a
RUN pip install "cython==0.29.37" \
 && pip install --no-build-isolation \
      "scikit-learn @ git+https://github.com/TomDLT/scikit-learn.git@${SKLEARN_FORK_COMMIT}"

# 3. The nmf_analysis package is NOT copied into the image: nmf_analysis/settings.py
#    resolves data/, models/ and logs/ relative to the package source, so it is
#    imported from the mounted repository instead (equivalent to `poetry install`,
#    which installs it in editable mode). Mount the repository at /work.
ENV PYTHONPATH=/work/Figure2_and_related_suppl/nmf_analysis/src

# 4. Classic Jupyter Notebook, constrained so that it does not change the pins above
RUN pip install "notebook==6.5.7" -c /tmp/requirements.txt \
 && pip check

WORKDIR /work
EXPOSE 8888
CMD ["jupyter", "notebook", "--ip=0.0.0.0", "--no-browser", "--allow-root"]

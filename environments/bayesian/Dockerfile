# Python 3.13 environment for the Bayesian genetic-interaction modelling
# (Figure3/bayesian-modelling-interactions). Package versions are the exact
# `pip freeze` captured when the published results were produced.
#
# Build (from the repository root):
#   docker build -f environments/bayesian/Dockerfile -t pd-subgroups-bayesian .
# Run the models:
#   docker run --rm -it -v "$PWD":/work -w /work/Figure3/bayesian-modelling-interactions pd-subgroups-bayesian python run.py
# Or Jupyter on http://localhost:8888:
#   docker run --rm -it -p 8888:8888 -v "$PWD":/work -w /work pd-subgroups-bayesian

# The full (non-slim) image ships gcc/g++, which PyTensor needs to compile its C backend.
FROM python:3.13.7-bookworm

ENV PIP_NO_CACHE_DIR=1 PIP_DISABLE_PIP_VERSION_CHECK=1 \
    PYTENSOR_FLAGS=base_compiledir=/tmp/pytensor

COPY environments/bayesian/requirements.txt /tmp/requirements.txt
RUN pip install -r /tmp/requirements.txt \
 && pip install jupyterlab -c /tmp/requirements.txt \
 && pip check

WORKDIR /work
EXPOSE 8888
CMD ["jupyter", "lab", "--ip=0.0.0.0", "--no-browser", "--allow-root"]

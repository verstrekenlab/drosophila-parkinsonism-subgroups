# R 3.6.1 environment for all R scripts in this repository
# (Figure 2 sleep features / plots / clustering + PCA, Figure 3 Jaccard, Figure 4 Fisher test).
#
# Build (from the repository root):
#   docker build -f environments/R/Dockerfile -t pd-subgroups-r .
# Run:
#   docker run --rm -it -v "$PWD":/work -w /work pd-subgroups-r

FROM ubuntu:20.04

ENV DEBIAN_FRONTEND=noninteractive \
    LANG=en_US.UTF-8 \
    TZ=Etc/UTC

# Official R 3.6.1 binary build from Posit (https://docs.posit.co/resources/install-r/)
RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      ca-certificates curl gdebi-core git locales \
      libcurl4-openssl-dev libssl-dev libxml2-dev libsqlite3-dev \
      libfontconfig1-dev libfreetype6-dev libpng-dev libjpeg-dev libtiff5-dev libcairo2-dev \
 && sed -i 's/# en_US.UTF-8/en_US.UTF-8/' /etc/locale.gen && locale-gen \
 && curl -fsSLO https://cdn.posit.co/r/ubuntu-2004/pkgs/r-3.6.1_1_amd64.deb \
 && gdebi -n r-3.6.1_1_amd64.deb \
 && rm r-3.6.1_1_amd64.deb \
 && ln -s /opt/R/3.6.1/bin/R /usr/local/bin/R \
 && ln -s /opt/R/3.6.1/bin/Rscript /usr/local/bin/Rscript \
 && rm -rf /var/lib/apt/lists/*

COPY environments/R/install_packages.R /tmp/install_packages.R
RUN Rscript /tmp/install_packages.R && rm /tmp/install_packages.R

WORKDIR /work
CMD ["R"]

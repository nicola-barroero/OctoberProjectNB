FROM ubuntu:22.04

ENV DEBIAN_FRONTEND=noninteractive

# -------------------------------------------------------
# System dependencies
# -------------------------------------------------------
RUN apt-get update && apt-get install -y --no-install-recommends \
    software-properties-common dirmngr gpg apt-transport-https ca-certificates \
    locales tzdata wget git pandoc \
    libcurl4-openssl-dev libssl-dev libxml2-dev libfontconfig1-dev \
    build-essential libgit2-dev libfreetype6-dev libharfbuzz-dev libfribidi-dev \
    libpng-dev libtiff5-dev libjpeg-dev && \
    rm -rf /var/lib/apt/lists/*

# -------------------------------------------------------
# Locale configuration
# -------------------------------------------------------
RUN locale-gen en_US.UTF-8
ENV LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8

# -------------------------------------------------------
# Install R (CRAN Ubuntu repo)
# -------------------------------------------------------
RUN wget -qO- https://cloud.r-project.org/bin/linux/ubuntu/marutter_pubkey.asc | \
    gpg --dearmor -o /etc/apt/trusted.gpg.d/cran-ubuntu.gpg && \
    add-apt-repository "deb https://cloud.r-project.org/bin/linux/ubuntu jammy-cran40/" && \
    apt-get update && apt-get install -y --no-install-recommends \
    r-base r-base-dev && \
    rm -rf /var/lib/apt/lists/*

# Set CRAN mirror globally
RUN echo 'options(repos = c(CRAN = "https://cloud.r-project.org"))' >> /etc/R/Rprofile.site

# -------------------------------------------------------
# Set working directory and copy project files
# -------------------------------------------------------
WORKDIR /project
COPY . /project

# -------------------------------------------------------
# Install required R dependencies
# -------------------------------------------------------
RUN R -q -e "install.packages(c( \
  'data.table','bench','ggplot2','collapse','dtplyr','dplyr','arrow', \
  'duckdb','DBI','tidyr','stringr','rmarkdown','knitr' \
), dependencies = TRUE)"

# -------------------------------------------------------
# Install OctoberProjectNB package
# -------------------------------------------------------
RUN R CMD INSTALL /project

# -------------------------------------------------------
# Create runtime directories (data & output)
# -------------------------------------------------------
RUN mkdir -p /data /out

# -------------------------------------------------------
# Default working directory for interactive use
# -------------------------------------------------------
WORKDIR /project

# -------------------------------------------------------
# Default command — interactive R session
# -------------------------------------------------------
CMD ["R"]

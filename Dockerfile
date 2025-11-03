FROM ubuntu:22.04


ENV DEBIAN_FRONTEND=noninteractive


# System dependencies
RUN apt-get update && apt-get install -y --no-install-recommends \
software-properties-common dirmngr gpg apt-transport-https ca-certificates \
locales tzdata wget git pandoc \
libcurl4-openssl-dev libssl-dev libxml2-dev libfontconfig1-dev \
build-essential libgit2-dev libfreetype6-dev libharfbuzz-dev libfribidi-dev \
libpng-dev libtiff5-dev libjpeg-dev && \
rm -rf /var/lib/apt/lists/*


# Locale
RUN locale-gen en_US.UTF-8
ENV LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8


# Install R
RUN wget -qO- https://cloud.r-project.org/bin/linux/ubuntu/marutter_pubkey.asc | gpg --dearmor -o /etc/apt/trusted.gpg.d/cran-ubuntu.gpg && \
add-apt-repository "deb https://cloud.r-project.org/bin/linux/ubuntu jammy-cran40/" && \
apt-get update && apt-get install -y --no-install-recommends r-base r-base-dev && \
rm -rf /var/lib/apt/lists/*


# Set CRAN repo
RUN echo 'options(repos = c(CRAN = "https://cloud.r-project.org"))' >> /etc/R/Rprofile.site


WORKDIR /project


# Copy project
COPY . /project


# Install required R packages
RUN R -q -e "install.packages(c('data.table','bench','ggplot2','collapse','dtplyr','dplyr','arrow','duckdb','DBI','tidyr','stringr','rmarkdown','knitr'), dependencies=TRUE)"


# Install OctoberProjectNB using base R
RUN R CMD INSTALL /project


# Create data and output directories
RUN mkdir -p /data /out


# Copy entrypoint
COPY entrypoint.sh /usr/local/bin/entrypoint.sh
RUN chmod +x /usr/local/bin/entrypoint.sh


ENTRYPOINT ["/usr/local/bin/entrypoint.sh"]
# Apotelesmathica - lean Shiny deployment image
#
# Uses rocker/r-ver (plain R, no shiny-server) and serves the app with
# shiny::runApp() directly, keeping the image small.
FROM rocker/r-ver:4.5.1

# System libraries required by the R package stack:
#   libcurl / libssl  -> curl, openssl, tidygeocoder (HTTP geocoding)
#   libxml2           -> xml2 (tidygeocoder dependency chain)
#   libsodium-dev     -> sodium (password hashing)
#   zlib1g-dev        -> compression support (httr/curl chain)
RUN apt-get update && apt-get install -y --no-install-recommends \
        libcurl4-openssl-dev \
        libssl-dev \
        libxml2-dev \
        libsodium-dev \
        zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

# Install R package Imports parsed from DESCRIPTION.
# Copied separately from the app source so this (slow) layer is cached
# unless DESCRIPTION changes.
COPY DESCRIPTION /app/DESCRIPTION
RUN Rscript -e 'imports <- read.dcf("/app/DESCRIPTION", fields = "Imports")[1, 1]; \
                pkgs <- trimws(sub("\\(.*", "", strsplit(imports, ",")[[1]])); \
                pkgs <- pkgs[nzchar(pkgs)]; \
                install.packages(pkgs, repos = "https://cloud.r-project.org"); \
                missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]; \
                if (length(missing) > 0) stop("Failed to install: ", paste(missing, collapse = ", "))'

# Copy the application source (see .dockerignore for exclusions)
COPY . /app

# SQLite database location for user accounts / saved charts.
# The APOTELESMATHICA_DB environment variable is read by
# R/storage/database.R to locate the database file; pointing it at the
# /data volume keeps accounts and saved charts across container restarts.
ENV APOTELESMATHICA_DB=/data/apotelesmathica.sqlite
VOLUME /data

EXPOSE 3838

CMD ["R", "-e", "shiny::runApp('/app', host = '0.0.0.0', port = 3838)"]

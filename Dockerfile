# NCAA Wrestling Tournament History -- Shiny app image
#
# Build and run locally (from the project root):
#   docker build -t ncaa-wrestling .
#   docker run --rm -p 3838:3838 ncaa-wrestling
#   -> http://localhost:3838
#
# The image holds only what the app needs at runtime: app.R, R/, modules/,
# articles/, data/app_tables.rds, www/brand/ and www/robots.txt. The data-raw/ pipeline is
# not run here -- rebuild data/app_tables.rds locally, commit it, then
# rebuild the image.

# R version matches renv.lock.
FROM rocker/r-ver:4.5.0

# System libraries for packages in renv.lock.
# curl (the CLI) is renv's downloader; without it renv falls back to R's
# internal one, which doesn't retry and has truncated package tarballs.
RUN apt-get update && apt-get install -y --no-install-recommends \
      curl \
      libcurl4-openssl-dev \
      libssl-dev \
      libxml2-dev \
      libfontconfig1-dev \
      libfreetype6-dev \
      libharfbuzz-dev \
      libfribidi-dev \
      libpng-dev \
      libjpeg-dev \
      libtiff-dev \
      libicu-dev \
      zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

# Install the locked package versions. Restore from Posit Package Manager's
# prebuilt Linux binaries for this Ubuntu release (much faster than building
# from source); the lockfile itself still says CRAN.
WORKDIR /app
COPY renv.lock renv.lock
RUN . /etc/os-release \
    && R -q -e "install.packages('renv', repos = 'https://cloud.r-project.org')" \
    && R -q -e "options(renv.config.repos.override = c(CRAN = 'https://packagemanager.posit.co/cran/__linux__/${VERSION_CODENAME}/latest')); renv::restore(lockfile = 'renv.lock', library = .libPaths()[1], prompt = FALSE)"

# App code and prepared data. Copied after the package install so code-only
# changes don't re-trigger it.
COPY app.R app.R
COPY R/ R/
COPY modules/ modules/
COPY articles/methodology.md articles/methodology.md
COPY articles/about.md articles/about.md
COPY data/app_tables.rds data/app_tables.rds
# Static brand files (favicon, wordmark, share image) served at /brand/.
COPY www/brand/ www/brand/
COPY www/robots.txt www/robots.txt

# Run as a non-root user.
RUN useradd --create-home shiny && chown -R shiny:shiny /app
USER shiny

EXPOSE 3838
CMD ["R", "-q", "-e", "shiny::runApp('/app', host = '0.0.0.0', port = 3838)"]

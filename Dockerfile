# ── Base image: Shiny Server + R 4.4.2 ──────────────────────────────────────
FROM rocker/shiny:4.4.2

# ── System libraries required by some R packages ────────────────────────────
RUN apt-get update && apt-get install -y --no-install-recommends \ 
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    && rm -rf /var/lib/apt/lists/*

# ── R package dependencies ───────────────────────────────────────────────────
RUN R -e "install.packages( \ 
    c('ggplot2', 'bslib', 'scales'), \
    repos = 'https://cran.rstudio.com/', \
    dependencies = TRUE)"

# ── Copy app into Shiny Server's default app directory ───────────────────────
# Shiny Server expects the entry-point to be named app.R (or ui.R / server.R)
COPY otomoto_visualizing_in_shiny_advanced_uncle_analytics_20260322.R \
     /srv/shiny-server/app/app.R
COPY data.csv /srv/shiny-server/app/data.csv

# ── Expose Shiny Server default port ─────────────────────────────────────────
EXPOSE 3838

CMD ["/usr/bin/shiny-server"]
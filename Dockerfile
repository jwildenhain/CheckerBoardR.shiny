# Use the official rocker shiny image
FROM rocker/shiny:latest

# System dependencies for xml2, plotly, Cairo PDF/EPS/SVG exports, health checks, and zombie reaping
RUN apt-get update && apt-get install -y --no-install-recommends \
    curl \
    libcairo2-dev \
    libcurl4-openssl-dev \
    libssl-dev \
    libfontconfig1-dev \
    libfreetype6-dev \
    libharfbuzz-dev \
    libfribidi-dev \
    libpng-dev \
    libxml2-dev \
    libxt-dev \
    tini \
    && rm -rf /var/lib/apt/lists/*

# Install required R packages (use image default binary repo when available)
RUN R -e "install.packages(c('plotly', 'ggplot2', 'RColorBrewer', 'jsonlite', 'xml2', 'readxl', 'svglite', 'htmltools'), Ncpus = 4)"

# Remove default Shiny apps
RUN rm -rf /srv/shiny-server/*

# Copy the application files to the container
COPY . /srv/shiny-server/

# Ensure proper ownership
RUN chown -R shiny:shiny /srv/shiny-server/

# Expose the shiny server port
EXPOSE 3838

HEALTHCHECK --interval=30s --timeout=5s --start-period=20s --retries=3 \
  CMD curl -fsS http://127.0.0.1:3838/ >/dev/null || exit 1

# Use tini as PID 1 so periodic healthcheck subprocesses are reaped cleanly
ENTRYPOINT ["/usr/bin/tini", "--"]

# Run the Shiny server
CMD ["/usr/bin/shiny-server"]

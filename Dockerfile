FROM rocker/shiny:4.3.2

# System dependencies needed by R packages
RUN apt-get update && apt-get install -y \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libfontconfig1-dev \
    && rm -rf /var/lib/apt/lists/*

# Install all required packages
RUN R -e "install.packages(c( \
    'httr', \
    'jsonlite', \
    'data.table', \
    'stringr', \
    'dplyr', \
    'tidyr', \
    'shiny', \
    'bslib', \
    'plotly', \
    'lubridate', \
    'DT' \
  ), repos='https://cran.rstudio.com/')"

# Copy app into the shiny server directory
COPY app.R /srv/shiny-server/app/app.R

# Shiny server config — disable logging noise
RUN echo 'run_as shiny;\n\
server {\n\
  listen 3838;\n\
  location / {\n\
    site_dir /srv/shiny-server/app;\n\
    log_dir /var/log/shiny-server;\n\
    directory_index off;\n\
  }\n\
}' > /etc/shiny-server/shiny-server.conf

EXPOSE 3838

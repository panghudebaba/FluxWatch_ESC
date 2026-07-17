ARG R_VERSION=4.4.1
FROM rocker/r-ver:${R_VERSION}

ARG RENV_VERSION=1.1.7

ENV RENV_CONFIG_AUTOLOADER_ENABLED=false \
    RENV_CONFIG_CACHE_ENABLED=false \
    RENV_PATHS_LIBRARY=/opt/renv/library \
    PORT=3838

RUN apt-get update && apt-get install -y --no-install-recommends \
    build-essential \
    git \
    curl \
    cmake \
    pandoc \
    gdal-bin \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libgit2-dev \
    libgdal-dev \
    libgeos-dev \
    libproj-dev \
    libudunits2-dev \
    libuv1-dev \
    libabsl-dev \
    libx11-dev \
    && rm -rf /var/lib/apt/lists/*


WORKDIR /app

RUN R -q -e "install.packages('renv', repos = 'https://cloud.r-project.org')"

COPY renv.lock renv.lock
COPY .Rprofile .Rprofile
COPY renv/activate.R renv/activate.R
COPY renv/settings.json renv/settings.json
COPY renv/cellar renv/cellar

RUN R -q -e "renv::restore(prompt = FALSE)"
RUN R -q -e "install.packages('pkgload', repos='http://mirrors.tuna.tsinghua.edu.cn/CRAN/')"


COPY . .

EXPOSE 3838

CMD ["Rscript", "docker/start-app.R"]

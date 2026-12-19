FROM rocker/geospatial:latest

#.............................................................................................................
# Docker image of the 'IceSat2R' R package (Rstudio Server + R + the geospatial stack of 'rocker/geospatial')
# It is built and pushed to Dockerhub as 'mlampros/icesat2r:rstudiodev' by '.github/workflows/docker_image.yml'
#.............................................................................................................

LABEL maintainer='Lampros Mouselimis'

# apt-get install -y awscli  # 'awscli' is no longer required as it is pre-installed on ubuntu, see: https://github.com/aws/aws-cli/issues/8978#issuecomment-2418086718

ENV DEBIAN_FRONTEND=noninteractive

RUN apt-get -y update && \
 apt-get install -y unzip && \
 R -e "install.packages('devtools', dependencies = TRUE, repos = 'https://cloud.r-project.org/')" && \
 R -e "install.packages(c( 'glue', 'sf', 'lwgeom', 'units', 'data.table', 'httr', 'utils', 'foreach', 'tools', 'doParallel', 'magrittr', 'leaflet', 'leafgl', 'leafsync', 'miniUI', 'shiny', 'rnaturalearth', 'rmarkdown', 'knitr', 'lubridate', 'rvest', 'DT', 'mapview', 'grDevices', 'stargazer', 'reshape2', 'plotly', 'geodist', 'CopernicusDEM', 'terra', 'testthat', 'remotes' ), repos =  'https://cloud.r-project.org/' )"

#..............................................................................
# whenever I push make sure that the 'IceSat2R' R package is updated in the
# docker image and not cached. The GitHub Action passes the current date-time
# as 'BUILD_DATE', so the layers that follow this 'ARG' are always rebuilt
#..............................................................................

ARG BUILD_DATE

RUN echo "$BUILD_DATE" && \
 R -e "remotes::install_github('mlampros/IceSat2R', upgrade = 'always', dependencies = TRUE, repos = 'https://cloud.r-project.org/')" && \
 apt-get autoremove -y && \
 apt-get clean && \
 rm -rf /var/lib/apt/lists/*

ENV USER=rstudio

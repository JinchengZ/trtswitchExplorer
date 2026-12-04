# trtswitch explorer in a container. Not yet built or tested: use the R
# version that the app was validated with, and pin the packages (renv).
FROM rocker/r-ver:4.6.1

RUN install2.r --error --skipinstalled \
    shiny bslib bsicons DT htmltools jsonlite base64enc \
    trtswitch survival ggplot2 \
    mirai promises readxl haven

COPY app.R /app/app.R
COPY R /app/R
WORKDIR /app

EXPOSE 3838
CMD ["R", "-e", "shiny::runApp('/app', host = '0.0.0.0', port = 3838)"]

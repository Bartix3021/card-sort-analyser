FROM rocker/shiny:latest

RUN R -e "install.packages(c('readr', 'stringi', 'dplyr', 'readxl'))"

WORKDIR /app

COPY . .

EXPOSE 3838

CMD ["R", "-e", "shiny::runApp('app.R', host = '0.0.0.0', port=3838)"]
FROM rocker/tidyverse:4.5.2

RUN R -q -e "packages <- c('dplyr', 'shiny', 'shinyjs', 'shinyWidgets', 'DT', 'packcircles', 'httr'); install.packages(packages, repos = 'https://cloud.r-project.org'); for (p in packages) stopifnot(requireNamespace(p, quietly = TRUE)); stopifnot(exists('recode_values', asNamespace('dplyr')))"

WORKDIR /app/parkrunmutuals
COPY parkrunmutuals/app.R parkrunmutuals/bubbles.R parkrunmutuals/startup.R parkrunmutuals/supabase-storage.R ./

EXPOSE 80
CMD ["Rscript", "-e", "source('startup.R'); app <- shiny::shinyAppDir('.'); prepare_shiny_assets(app); shiny::runApp(app, host = '0.0.0.0', port = as.integer(Sys.getenv('PORT', '80')))"]

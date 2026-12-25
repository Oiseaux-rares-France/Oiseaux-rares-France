# Fabrique la page d'une région. Lancé automatiquement par index.Rmd :
#   Rscript R/page_region.R paca site
args <- commandArgs(TRUE)
source("R/fonctions.R", encoding = "UTF-8")
region <- la_region(args[1])
rmarkdown::render("region.Rmd", quiet = TRUE,
  output_dir = file.path(args[2], region$id), output_file = "index.html",
  params = list(region = region$id, titre = paste("Oiseaux rares", region$dans)))

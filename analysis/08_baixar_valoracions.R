# 08_baixar_valoracions.R
# Copia les valoracions del Google Sheets a analysis/valoracions/valoracions.csv
# perquè en quedi còpia a Git (D27). Fa servir la configuració privada de l'app
# (app/validacio/privat/, fora de Git). Executar des de l'arrel del projecte.

library(googlesheets4)
library(readr)
library(dplyr)

privat <- "app/validacio/privat"
cfg <- new.env()
sys.source(file.path(privat, "config.R"), envir = cfg)
gs4_auth(path = file.path(privat, "clau_google.json"))

# Tot com a text, per evitar problemes amb el format de nombres
vals <- read_sheet(cfg$FULL_ID, col_types = "c")

desti <- "analysis/valoracions/valoracions.csv"
if (file.exists(desti)) {
  vell <- read_csv(desti, col_types = cols(.default = "c"))
  cat("CSV anterior:", nrow(vell), "files\n")
}
cat("Google Sheets:", nrow(vals), "files\n\n")

cat("Valoracions per persona i versió del motor:\n")
print(count(vals, valorador, versio), n = Inf)

write_csv(vals, desti)
cat("\nGuardat a", desti, "\n")

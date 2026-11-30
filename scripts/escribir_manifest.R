# Genera manifest.json (lo necesita Connect Cloud) solo con los ficheros
# que usa la app, sin logs ni Excel.
ficheros <- c(
  "app.R", "config_fuentes.R",
  list.files("R", full.names = TRUE),
  "data/panel.rds", "data/ultimo_mes.txt",
  list.files("data_raw", pattern = "\\.rds$", recursive = TRUE, full.names = TRUE),
  list.files("www", full.names = TRUE)
)
ficheros <- ficheros[file.exists(ficheros)]
rsconnect::writeManifest(appDir = ".", appFiles = ficheros, appPrimaryDoc = "app.R")
cat("manifest.json con", length(ficheros), "ficheros\n")

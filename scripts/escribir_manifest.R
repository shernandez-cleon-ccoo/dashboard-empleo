# Genera manifest.json (lo necesita Connect Cloud) solo con los ficheros
# que usa la app, sin logs ni Excel.
ficheros <- c(
  "app.R", "config_fuentes.R",
  list.files("R", full.names = TRUE),
  "data/panel.rds", "data/ultimos_meses.txt", "data/geo.rds", "data/logo.rds", "data/historico_afiliacion.csv",
  list.files("data_raw", pattern = "\\.rds$", recursive = TRUE, full.names = TRUE),
  list.files("www", full.names = TRUE)
)
ficheros <- ficheros[file.exists(ficheros)]
rsconnect::writeManifest(appDir = ".", appFiles = ficheros, appPrimaryDoc = "app.R")

# Los paquetes que GitHub Actions instala con "any::" quedan anotados con
# Source "any" y Repository "RSPM" (un alias, no una dirección). Connect
# Cloud no sabe resolverlo y falla ("unsupported protocol scheme").
# Se sustituyen por la dirección real de Posit Package Manager.
repo <- "https://packagemanager.posit.co/cran/latest"
txt <- readLines("manifest.json", warn = FALSE)
txt <- gsub('"Source": "any"', '"Source": "CRAN"', txt, fixed = TRUE)
txt <- gsub('"Repository": "RSPM"', paste0('"Repository": "', repo, '"'), txt, fixed = TRUE)
writeLines(txt, "manifest.json")

m <- jsonlite::read_json("manifest.json")
malos <- Filter(function(p) !grepl("^https?://", p$Repository %||% ""), m$packages)
if (length(malos)) stop("Paquetes sin repositorio válido: ", paste(names(malos), collapse = ", "))
cat("manifest.json con", length(ficheros), "ficheros y", length(m$packages), "paquetes, todos con repositorio válido\n")

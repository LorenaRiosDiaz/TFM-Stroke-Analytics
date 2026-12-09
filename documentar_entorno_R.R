# Captura de dependencias del TFM. No instala ni actualiza paquetes.
# Ejecutar desde la raiz del proyecto, en el entorno R usado para Shiny.
raiz <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
stopifnot(all(dir.exists(file.path(raiz, c("R", "dashboard", "results")))))
stopifnot(file.exists(file.path(raiz, "dashboard", "app.R")))

ruta <- file.path(raiz, "results", "reproducibility", "R")
dir.create(ruta, recursive = TRUE, showWarnings = FALSE)
historico <- read.csv(file.path(ruta, "versiones_paquetes.csv"),
                      colClasses = "character", stringsAsFactors = FALSE)
stopifnot(all(c("Paquete", "Version") %in% names(historico)))
# Los paquetes de R base, como splines, dependen de la version de R.
dashboard <- c("shiny", "bslib", "bsicons", "DT", "plotly", "ggplot2",
               "dplyr", "scales", "readr", "tidyr", "tibble")
paquetes <- sort(unique(c(historico$Paquete, dashboard)))
# Si renv existe, detectar referencias adicionales en los scripts reales.
if (requireNamespace("renv", quietly = TRUE)) {
  deps <- lapply(c("R", "dashboard"), function(d) {
    renv::dependencies(path = file.path(raiz, d), progress = FALSE)
  })
  extras <- unique(unlist(lapply(deps, function(x) x$Package)))
  paquetes <- sort(unique(c(paquetes, extras[!is.na(extras) & nzchar(extras)])))
  paquetes <- setdiff(paquetes, "R")
}
version_actual <- function(p) {
  tryCatch(as.character(utils::packageVersion(p)),
           error = function(e) NA_character_)
}
actuales <- vapply(paquetes, version_actual, character(1))
esperadas <- historico$Version[match(paquetes, historico$Paquete)]
# bslib aparece en el sessionInfo original, aunque no en el CSV.
esperadas[paquetes == "bslib"] <- "0.12.0"
estado <- ifelse(is.na(actuales), "NO INSTALADO",
                 ifelse(is.na(esperadas), "DOCUMENTADO",
                        ifelse(actuales == esperadas, "COINCIDE", "REVISAR")))
inventario <- data.frame(Paquete = paquetes, Version = unname(actuales),
                         Version_original = esperadas, Estado = estado)
write.csv(inventario, file.path(ruta, "dependencias_entrega_R.csv"),
          row.names = FALSE, na = "", fileEncoding = "UTF-8")
print(inventario, row.names = FALSE)
cat("\nVersion de R:", as.character(getRversion()), "\n")
cat("Inventario generado: results/reproducibility/R/dependencias_entrega_R.csv\n")
if (as.character(getRversion()) != "4.6.1" || any(estado %in% c("NO INSTALADO", "REVISAR"))) {
  cat("Hay diferencias o paquetes ausentes. No se genera un lockfile nuevo.\n")
} else if (!requireNamespace("renv", quietly = TRUE)) {
  cat("Inventario completo. renv no esta instalado; no se ha creado renv.lock.\n")
} else {
  # snapshot de las bibliotecas actuales sin activar renv ni ejecutar init/restore.
  destino <- file.path(raiz, "renv.lock")
  if (file.exists(destino)) {
    cat("Ya existe renv.lock; se conserva. Revisar antes de reemplazarlo.\n")
  } else {
    renv::snapshot(project = raiz, library = .libPaths(),
                   lockfile = destino,
                   packages = paquetes, prompt = FALSE, force = FALSE,
                   repos = c(CRAN = "https://cloud.r-project.org"))
    if (file.exists(destino)) cat("renv.lock generado. Pendiente de prueba de restauracion.\n")
  }
}

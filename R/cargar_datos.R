# =============================================================================
# Reconstruye los datos del proyecto a partir de redes - proyecto - sara reina.Rmd
# -----------------------------------------------------------------------------
# Ejecuta solo la parte del documento que construye los datos (catálogo,
# diccionario, menciones, actores de la red, matriz Y y proyecciones), es decir,
# todo lo que está antes de la sección "Análisis de tono dirigido".
# Las secciones posteriores leen resultados guardados por los scripts de R/
# (tono, SBM, espacio latente), así que no se ejecutan aquí: de lo contrario,
# un script no podría actualizar un resultado que el propio documento necesita.
#
# Los objetos quedan en el entorno global, visibles para el script que lo llama.
# =============================================================================

.codigo_rmd <- readLines(knitr::purl("redes - proyecto - sara reina.Rmd",
                                     output = tempfile(fileext = ".R"),
                                     quiet = TRUE),
                         encoding = "UTF-8")
.corte_rmd <- grep("^## ----validacion-tono", .codigo_rmd)
if (length(.corte_rmd) != 1) {
  stop("No se encontró el inicio de la sección de tono en el Rmd.")
}
.archivo_rmd <- tempfile(fileext = ".R")
writeLines(.codigo_rmd[seq_len(.corte_rmd - 1)], .archivo_rmd, useBytes = TRUE)
source(.archivo_rmd, encoding = "UTF-8", local = globalenv())
rm(.codigo_rmd, .corte_rmd, .archivo_rmd, envir = globalenv())

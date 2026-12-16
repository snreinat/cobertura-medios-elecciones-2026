# =============================================================================
# Actualiza todos los resultados después de un cambio en la base o el diccionario
# -----------------------------------------------------------------------------
# Corre en orden:
#   1. Pares título–actor y su tono (no gasta créditos si todos los pares ya
#      están clasificados en la caché; si hubiera pares nuevos, los envía por
#      la Batch API y muestra el costo estimado).
#   2. Capas de tono e índice de favorabilidad.
#   3. SBM bipartito con bootstrap (unos 15 minutos).
#   4. Modelo de espacio latente con la cadena completa (unos 8 minutos).
#   5. Compila redes - proyecto - sara reina.Rmd.
#
# Cada script se corre en un entorno limpio, como si se ejecutara por separado.
# =============================================================================

pasos <- c("R/tono_clasificacion.R",
           "R/tono_indice.R",
           "R/sbm_bipartito.R",
           "R/espacio_latente.R")

inicio_total <- Sys.time()
for (script in pasos) {
  cat("\n\n==========", script, "==========\n")
  inicio <- Sys.time()
  source(script, encoding = "UTF-8", local = new.env())
  cat("\n---", script, "terminó en", format(round(Sys.time() - inicio, 1)), "---\n")
}

cat("\n\n========== Compilando redes - proyecto - sara reina.Rmd ==========\n")
rmarkdown::render("redes - proyecto - sara reina.Rmd", envir = new.env(), quiet = TRUE)

cat("\nTodo listo en", format(round(Sys.time() - inicio_total, 1)), "\n")

# =============================================================================
# Validación de la precisión del diccionario de actores (Fase A7)
# -----------------------------------------------------------------------------
# Toma una muestra aleatoria de 5 detecciones por actor (150 pares título–actor)
# entre los pares de la red, para revisar a mano si el título realmente se
# refiere a ese actor político (y no a un homónimo, un lugar u otra persona).
#
# Precisión = proporción de detecciones correctas, por actor y en total.
#
# Archivos:
#   datos/validacion_diccionario.xlsx -> hoja para revisar (no se sobrescribe)
#
# En la columna "correcto" escriba SI o NO. Use "comentario" para anotar a
# quién se refiere el título cuando no es el actor.
# Después de revisar, vuelva a correr este script: si la hoja ya tiene
# respuestas, calcula la precisión en lugar de generar una muestra nueva.
# =============================================================================

library(dplyr)
library(readr)
library(readxl)
library(writexl)

ruta_hoja <- "datos/validacion_diccionario.xlsx"

if (!file.exists(ruta_hoja)) {
  # Generar la muestra a partir de los pares de la red (diccionario corregido)
  pares <- read_csv("datos/tono/tono_pares.csv", show_col_types = FALSE)

  set.seed(2028)
  muestra <- pares |>
    distinct(id, actor, .keep_all = TRUE) |>
    group_by(actor) |>
    slice_sample(n = 5) |>
    ungroup() |>
    slice_sample(prop = 1) |>                       # orden aleatorio
    transmute(n = row_number(), actor, mencion, titulo, medio, fecha,
              correcto = "", comentario = "")

  write_xlsx(muestra, ruta_hoja)
  cat("Hoja creada con", nrow(muestra), "detecciones:", ruta_hoja, "\n")

} else {
  # Calcular la precisión con las respuestas
  revision <- read_excel(ruta_hoja) |>
    mutate(correcto = toupper(trimws(correcto)))

  faltan <- sum(!revision$correcto %in% c("SI", "SÍ", "NO"))
  if (faltan > 0) cat("Atención:", faltan, "filas sin respuesta SI/NO.\n")

  revision <- revision |>
    filter(correcto %in% c("SI", "SÍ", "NO")) |>
    mutate(ok = correcto != "NO")

  total <- binom.test(sum(revision$ok), nrow(revision))
  cat(sprintf("\nPrecisión global: %.1f %% (%d de %d), IC 95 %%: %.1f–%.1f %%\n",
              100 * mean(revision$ok), sum(revision$ok), nrow(revision),
              100 * total$conf.int[1], 100 * total$conf.int[2]))

  cat("\nActores con al menos un error:\n")
  revision |>
    group_by(actor) |>
    summarise(revisados = n(), correctos = sum(ok), .groups = "drop") |>
    filter(correctos < revisados) |>
    print(n = Inf)

  cat("\nDetecciones incorrectas:\n")
  revision |> filter(!ok) |> select(actor, titulo, comentario) |> print(n = Inf, width = Inf)
}

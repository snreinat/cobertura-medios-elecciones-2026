# =============================================================================
# Clasificación del tono dirigido de todos los pares título–actor (Fase B5)
# -----------------------------------------------------------------------------
# Método principal:        Claude Sonnet 5.5
# Análisis de sensibilidad: Claude Haiku 5.5
# Ambos usan las instrucciones validadas en la Fase B4 (R/tono_comun.R).
#
# Requisitos
#   - Abrir el proyecto con Proyecto.Rproj.
#   - ANTHROPIC_API_KEY en .Renviron (nunca en este archivo).
#
# Batch API
#   Los pares se envían como un lote a la Batch API de Anthropic: mismo modelo
#   y mismas instrucciones, a mitad de precio. Anthropic procesa el lote en sus
#   servidores (normalmente en menos de una hora; como máximo 24 horas).
#   El estado de cada lote se guarda en datos/tono/batch_<modelo>_<n>.json.
#   Si cierra R o apaga el computador, al volver a correr el script se retoma
#   el mismo lote y se descargan sus resultados, sin enviarlo ni pagarlo de nuevo.
#
# Seguridad de costos
#   El script cuenta los pares y estima el costo ANTES de llamar a la API.
#   Solo clasifica si cambia `confirmar <- FALSE` a `confirmar <- TRUE`.
#
# Caché
#   datos/tono/tono_cache.csv guarda cada predicción con la URL normalizada y
#   el actor como clave. Los pares que fallen quedan pendientes y se envían en
#   un lote nuevo, más pequeño, al volver a correr el script.
#
# Resultado
#   datos/tono/tono_pares.csv: una fila por par (artículo, actor de la red),
#   con las etiquetas de Sonnet y de Haiku.
# =============================================================================

library(dplyr)
library(stringr)
library(readr)
library(tidyr)
library(purrr)
library(ellmer)

confirmar <- TRUE    # costo revisado: ~14 USD con Batch API

# -----------------------------------------------------------------------------
# 1. Reconstruir los objetos del documento principal
#    (catalogo, diccionario, menciones, actores_red)
# -----------------------------------------------------------------------------
source("R/cargar_datos.R", encoding = "UTF-8")   # datos del Rmd, sin las secciones de resultados
source("R/tono_comun.R", encoding = "UTF-8")   # instrucciones, consulta(), leer_etiqueta()

# -----------------------------------------------------------------------------
# 2. Pares título–actor de la red
# -----------------------------------------------------------------------------
normalizar_url <- function(u) {
  u |> str_to_lower() |> str_replace("^https?://(www\\.)?", "") |>
    str_replace("[?#].*$", "") |> str_replace("/+$", "")
}

# Texto exacto con el que el título nombra al actor (p. ej., "Paloma", "el Tigre").
# La posición se busca en el título normalizado; si la normalización cambió la
# longitud del título, se usa el nombre completo del actor.
pares <- menciones |>
  filter(actor %in% actores_red$actor) |>
  left_join(catalogo |> select(id, titulo, titulo_norm), by = "id") |>
  left_join(diccionario |> select(actor, patron), by = "actor") |>
  mutate(clave = paste(normalizar_url(url), actor, sep = "|")) |>
  rowwise() |>
  mutate(
    pos     = list(str_locate(titulo_norm, regex(patron))),
    mencion = if (nchar(titulo_norm) == nchar(titulo) && !is.na(pos[1, 1])) {
      substr(titulo, pos[1, 1], pos[1, 2])
    } else {
      actor
    }
  ) |>
  ungroup() |>
  select(clave, id, medio, fecha, url, actor, mencion, titulo) |>
  distinct(clave, .keep_all = TRUE)

cat("Pares título–actor:", nrow(pares), "\n")
cat("Artículos:", n_distinct(pares$id), " | Actores:", n_distinct(pares$actor), "\n")

# -----------------------------------------------------------------------------
# 3. Caché y estimación de costo
# -----------------------------------------------------------------------------
ruta_cache <- "datos/tono/tono_cache.csv"
cache <- if (file.exists(ruta_cache)) {
  read_csv(ruta_cache, col_types = cols(.default = col_character()))
} else {
  tibble(clave = character(), metodo = character(), prediccion = character())
}

guardar_cache <- function(nuevas) {
  cache <<- bind_rows(cache, nuevas) |> distinct(clave, metodo, .keep_all = TRUE)
  write_csv(cache, ruta_cache)
}

pendientes <- function(metodo_actual) {
  pares |> anti_join(cache |> filter(metodo == metodo_actual), by = "clave")
}

# Aproximación: ~4 caracteres por token; la salida es una sola etiqueta.
# Los precios de la Batch API son la mitad de los normales.
tokens_sistema <- nchar(instrucciones) / 4
tokens_consulta <- mean(nchar(pmap_chr(list(pares$titulo, pares$actor, pares$mencion),
                                       consulta))) / 4
precios <- tibble(metodo = c("sonnet", "haiku"),
                  entrada = c(2, 0.10) / 2, salida = c(10, 0.50) / 2)   # USD por millón de tokens, Batch API

estimacion <- precios |>
  mutate(pares_pendientes = map_int(metodo, ~ nrow(pendientes(.x))),
         usd = pares_pendientes * ((tokens_sistema + tokens_consulta) * entrada +
                                   5 * salida) / 1e6)
print(estimacion |> select(metodo, pares_pendientes, usd))
cat("Costo total estimado (USD):", round(sum(estimacion$usd), 2), "\n")

if (!confirmar) {
  stop("Revise el costo estimado y cambie `confirmar <- TRUE` para clasificar.",
       call. = FALSE)
}

# -----------------------------------------------------------------------------
# 4. Clasificación con la Batch API
# -----------------------------------------------------------------------------
clasificar_batch <- function(modelo, nombre_metodo) {
  faltan <- pendientes(nombre_metodo)
  if (nrow(faltan) == 0) return(invisible())

  # Un archivo de estado por lote: mismo modelo y mismo número de pares
  # pendientes = mismo lote, que se retoma en vez de enviarse otra vez
  ruta_lote <- sprintf("datos/tono/batch_%s_%d.json", nombre_metodo, nrow(faltan))
  cat("\n", nombre_metodo, ": lote de ", nrow(faltan), " pares (", ruta_lote, ")\n", sep = "")

  chat_base <- chat_anthropic(model = modelo, system_prompt = instrucciones,
                              echo = "none")
  textos <- pmap_chr(list(faltan$titulo, faltan$actor, faltan$mencion), consulta)

  # Espera hasta que Anthropic termine el lote y descarga las respuestas
  respuestas <- batch_chat_text(chat_base, prompts = as.list(textos),
                                path = ruta_lote, wait = TRUE)

  guardar_cache(faltan |>
    transmute(clave, metodo = nombre_metodo,
              prediccion = leer_etiqueta(respuestas)) |>
    filter(!is.na(prediccion)))   # los fallos quedan pendientes para un lote nuevo

  cat("  clasificados:", sum(!is.na(leer_etiqueta(respuestas))), "de", nrow(faltan), "\n")
}

clasificar_batch("claude-sonnet-5-5", "sonnet")
clasificar_batch("claude-haiku-5-5",  "haiku")

# -----------------------------------------------------------------------------
# 5. Resultado y resumen
# -----------------------------------------------------------------------------
tono <- pares |>
  left_join(cache |> pivot_wider(names_from = metodo, values_from = prediccion),
            by = "clave") |>
  select(id, medio, fecha, url, actor, mencion, titulo, sonnet, haiku)

write_csv(tono, "datos/tono/tono_pares.csv")

cat("\nPares sin etiqueta (volver a correr el script para completarlos):\n")
print(colSums(is.na(tono[, c("sonnet", "haiku")])))

cat("\nDistribución de etiquetas:\n")
print(tono |> pivot_longer(c(sonnet, haiku), names_to = "metodo", values_to = "etiqueta") |>
        count(metodo, etiqueta) |>
        pivot_wider(names_from = etiqueta, values_from = n, values_fill = 0))

cat("\nCoincidencia Sonnet–Haiku:",
    round(mean(tono$sonnet == tono$haiku, na.rm = TRUE), 3), "\n")

# Tono por bloque de segunda vuelta (Sonnet)
actores_clasificacion <- read_csv("datos/actores_clasificacion.csv", show_col_types = FALSE)
tono |>
  left_join(actores_clasificacion |> select(actor, apoyo_2v), by = "actor") |>
  filter(!is.na(sonnet)) |>
  count(apoyo_2v, sonnet) |>
  group_by(apoyo_2v) |>
  mutate(prop = round(n / sum(n), 3)) |>
  ungroup() |>
  pivot_wider(names_from = sonnet, values_from = c(n, prop), values_fill = 0) |>
  print(width = Inf)

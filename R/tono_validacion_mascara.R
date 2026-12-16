# =============================================================================
# Efecto de ocultar los nombres en la clasificación de Sonnet (Fase B4c)
# -----------------------------------------------------------------------------
# En el etiquetado humano los nombres estaban ocultos ([ACTOR], [OTRO]); Sonnet
# clasificó los títulos con los nombres reales. Este script clasifica de nuevo con
# Sonnet los 100 pares nuevos de la ronda 2, esta vez con los nombres ocultos, y
# compara:
#   1. el acuerdo con las etiquetas humanas con y sin nombres,
#   2. el acuerdo de Sonnet consigo mismo con y sin nombres,
#   3. el tono neto por bloque (Cepeda / De la Espriella) en cada versión.
#
# Costo: 100 consultas a Sonnet, menos de 0,10 USD.
# Caché: datos/tono/validacion_mascara_cache.csv (no se vuelve a pagar).
# Resultado: datos/tono/validacion_mascara.csv
# =============================================================================

library(dplyr)
library(stringr)
library(readr)
library(readxl)
library(purrr)
library(ellmer)

set.seed(2026)
etiquetas <- c("NEG", "NEU", "POS")
puntaje   <- c(NEG = -1, NEU = 0, POS = 1)
source("R/tono_comun.R", encoding = "UTF-8")   # instrucciones, leer_etiqueta()

# Instrucciones para la versión con nombres ocultos: mismas reglas, pero el actor
# evaluado aparece como [ACTOR] y los demás como [OTRO]
instrucciones_mascara <- str_replace(
  instrucciones,
  fixed(paste("noticia política en español y el nombre de un actor político (una persona o",
              "una agrupación) mencionado en ese título. Clasifica cómo presenta el título",
              "a ESE actor.", sep = "\n")),
  paste("noticia política en español. En el título, el actor político que debes evaluar",
        "aparece como [ACTOR] y los demás actores políticos como [OTRO]. Clasifica cómo",
        "presenta el título a [ACTOR].", sep = "\n")
)
stopifnot(!identical(instrucciones_mascara, instrucciones))

# -----------------------------------------------------------------------------
# 1. Datos: los 100 pares nuevos de la ronda 2, con la etiqueta humana y la de
#    Sonnet con nombres
# -----------------------------------------------------------------------------
clave_2 <- read_csv("datos/tono/etiquetado_clave_2.csv", show_col_types = FALSE)
pred_2  <- read_csv("datos/tono/validacion_2_predicciones.csv", show_col_types = FALSE,
                    col_types = cols(par = col_character()))
actores <- read_csv("datos/actores_clasificacion.csv", show_col_types = FALSE)

pares <- clave_2 |>
  filter(tipo == "nuevo") |>
  transmute(par = as.character(n), actor, titulo_oculto) |>
  inner_join(pred_2 |> filter(metodo == "sonnet") |>
               select(par, humano, dudoso, con_nombres = prediccion), by = "par") |>
  left_join(actores |> select(actor, apoyo_2v), by = "actor")
stopifnot(nrow(pares) == 100)

# -----------------------------------------------------------------------------
# 2. Clasificación con nombres ocultos
# -----------------------------------------------------------------------------
ruta_cache <- "datos/tono/validacion_mascara_cache.csv"
cache <- if (file.exists(ruta_cache)) {
  read_csv(ruta_cache, col_types = cols(.default = col_character()))
} else {
  tibble(par = character(), prediccion = character())
}

faltan <- pares |> anti_join(cache, by = "par")
if (nrow(faltan) > 0) {
  cat("Pares por clasificar:", nrow(faltan), "\n")
  chat_base <- chat_anthropic(model = "claude-sonnet-5-5",
                              system_prompt = instrucciones_mascara, echo = "none")
  textos <- sprintf("Título: %s", faltan$titulo_oculto)
  respuestas <- map_chr(textos, function(t) {
    tryCatch(chat_base$clone()$chat(t), error = function(e) NA_character_)
  })
  cache <- bind_rows(cache, tibble(par = faltan$par, prediccion = leer_etiqueta(respuestas))) |>
    filter(!is.na(prediccion)) |>
    distinct(par, .keep_all = TRUE)
  write_csv(cache, ruta_cache)
}

resultado <- pares |>
  inner_join(cache |> rename(sin_nombres = prediccion), by = "par")
write_csv(resultado, "datos/tono/validacion_mascara.csv")
cat("Pares clasificados con nombres ocultos:", nrow(resultado), "de 100\n")

# -----------------------------------------------------------------------------
# 3. Comparación
# -----------------------------------------------------------------------------
kappa <- function(a, b) {
  m  <- table(factor(a, etiquetas), factor(b, etiquetas))
  po <- sum(diag(m)) / sum(m)
  pe <- sum(rowSums(m) * colSums(m)) / sum(m)^2
  (po - pe) / (1 - pe)
}
f1_macro <- function(verdad, pred) {
  m <- table(factor(verdad, etiquetas), factor(pred, etiquetas))
  mean(sapply(etiquetas, function(k) {
    p <- m[k, k] / sum(m[, k]); r <- m[k, k] / sum(m[k, ])
    if (is.nan(p) || is.nan(r) || p + r == 0) 0 else 2 * p * r / (p + r)
  }))
}

cat("\n== Acuerdo con las etiquetas humanas ==\n")
print(tibble(
  version  = c("con nombres", "sin nombres"),
  exactitud = c(mean(resultado$con_nombres == resultado$humano),
                mean(resultado$sin_nombres == resultado$humano)),
  f1_macro = c(f1_macro(resultado$humano, resultado$con_nombres),
               f1_macro(resultado$humano, resultado$sin_nombres)),
  kappa    = c(kappa(resultado$humano, resultado$con_nombres),
               kappa(resultado$humano, resultado$sin_nombres))
))

cat("\n== Sonnet con nombres frente a Sonnet sin nombres ==\n")
print(table(con_nombres = factor(resultado$con_nombres, etiquetas),
            sin_nombres = factor(resultado$sin_nombres, etiquetas)))
cat("Acuerdo:", round(mean(resultado$con_nombres == resultado$sin_nombres), 3),
    " | kappa:", round(kappa(resultado$con_nombres, resultado$sin_nombres), 3), "\n")

cat("\n== Tono neto por bloque (promedio de POS = +1, NEU = 0, NEG = -1) ==\n")
resultado |>
  filter(apoyo_2v %in% c("Cepeda", "De la Espriella")) |>
  group_by(bloque = apoyo_2v) |>
  summarise(pares = n(),
            humano      = mean(puntaje[humano]),
            con_nombres = mean(puntaje[con_nombres]),
            sin_nombres = mean(puntaje[sin_nombres])) |>
  print()

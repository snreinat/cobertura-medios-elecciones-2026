# =============================================================================
# Prueba piloto del tono dirigido (Fase B2)
# -----------------------------------------------------------------------------
# Clasifica 20 pares título–actor con tres métodos:
#   1. pysentimiento (modelo de tono dirigido, vía reticulate)
#   2. Claude Haiku 5.5 (API de Anthropic, vía ellmer)
#   3. Claude Sonnet 5.5 (API de Anthropic, vía ellmer)
#
# Requisitos:
#   - Abrir el proyecto con Proyecto.Rproj (para que las rutas sean relativas).
#   - ANTHROPIC_API_KEY guardada en .Renviron.
#   - pysentimiento instalado con reticulate (py_require("pysentimiento")).
#
# Resultado: datos/tono/piloto_20.csv
# =============================================================================

library(dplyr)
library(stringr)
library(stringi)
library(readr)
library(tidyr)
library(ellmer)
library(reticulate)

# -----------------------------------------------------------------------------
# 1. Reconstruir los objetos del documento principal
#    (catalogo, diccionario, menciones, actores_red)
# -----------------------------------------------------------------------------
codigo <- knitr::purl("redes - proyecto - sara reina.Rmd", output = tempfile(fileext = ".R"),
                      quiet = TRUE)
source(codigo, encoding = "UTF-8")

# -----------------------------------------------------------------------------
# 2. Muestra de 20 pares título–actor
#    Un par por actor, para 20 actores distintos de la red
# -----------------------------------------------------------------------------
set.seed(2026)

pares <- menciones |>
  filter(actor %in% actores_red$actor) |>
  left_join(catalogo |> select(id, titulo, titulo_norm), by = "id") |>
  left_join(diccionario |> select(actor, patron), by = "actor") |>
  group_by(actor) |>
  slice_sample(n = 1) |>
  ungroup() |>
  slice_sample(n = 20)

# Texto exacto con el que el título nombra al actor (p. ej., "Paloma", "el Tigre").
# La posición se busca en el título normalizado; si la normalización cambió la
# longitud del título, se usa el nombre completo del actor.
pares <- pares |>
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
  select(id, medio, fecha, actor, mencion, titulo)

# -----------------------------------------------------------------------------
# 3. Método 1: pysentimiento (tono dirigido)
# -----------------------------------------------------------------------------
Sys.setenv(RETICULATE_PYTHON = "managed")
py_require("pysentimiento")
pys <- import("pysentimiento")
analizador <- pys$create_analyzer(task = "targeted_sentiment", lang = "es")

salidas <- analizador$predict(as.list(pares$titulo), target = as.list(pares$mencion))

pares$pysentimiento <- vapply(salidas, function(s) s$output, character(1))
pares$prob_pys      <- vapply(salidas, function(s) max(unlist(s$probas)), numeric(1))

# -----------------------------------------------------------------------------
# 4. Métodos 2 y 3: modelos de lenguaje (Claude)
# -----------------------------------------------------------------------------
instrucciones <- paste(
  "Eres un codificador de contenido periodístico.",
  "Vas a leer el título de una noticia colombiana de la campaña presidencial de 2026",
  "y el nombre de un actor político mencionado en ese título.",
  "Clasifica el tono con el que el título presenta a ESE actor:",
  "- POS: lo presenta de forma favorable (logros, apoyos recibidos, elogios, ventaja, buena imagen).",
  "- NEG: lo presenta de forma desfavorable (críticas, acusaciones, escándalos, ataques, fracasos),",
  "  incluso si la crítica proviene de otro actor citado en el título.",
  "- NEU: lo menciona de forma informativa, sin carga favorable ni desfavorable hacia él.",
  "Evalúa solo el tono hacia el actor indicado, no hacia otros actores ni el tono general del título.",
  "Responde únicamente con una de estas tres etiquetas: POS, NEG o NEU.",
  sep = "\n"
)

clasificar_llm <- function(titulo, actor, mencion, modelo) {
  chat <- chat_anthropic(model = modelo, system_prompt = instrucciones, echo = "none")
  consulta <- sprintf("Título: %s\nActor: %s (aparece en el título como \"%s\")",
                      titulo, actor, mencion)
  respuesta <- chat$chat(consulta)
  str_extract(str_to_upper(respuesta), "POS|NEG|NEU")
}

pares$haiku  <- mapply(clasificar_llm, pares$titulo, pares$actor, pares$mencion,
                       MoreArgs = list(modelo = "claude-haiku-5-5"), USE.NAMES = FALSE)
pares$sonnet <- mapply(clasificar_llm, pares$titulo, pares$actor, pares$mencion,
                       MoreArgs = list(modelo = "claude-sonnet-5-5"), USE.NAMES = FALSE)

# -----------------------------------------------------------------------------
# 5. Guardar y mostrar
# -----------------------------------------------------------------------------
dir.create("datos/tono", showWarnings = FALSE, recursive = TRUE)
write_csv(pares, "datos/tono/piloto_20.csv")

pares |>
  select(actor, mencion, titulo, pysentimiento, haiku, sonnet) |>
  print(n = 20, width = Inf)

# Coincidencia entre métodos
c(pys_vs_haiku    = mean(pares$pysentimiento == pares$haiku,  na.rm = TRUE),
  pys_vs_sonnet   = mean(pares$pysentimiento == pares$sonnet, na.rm = TRUE),
  haiku_vs_sonnet = mean(pares$haiku         == pares$sonnet, na.rm = TRUE))

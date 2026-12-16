# =============================================================================
# Validación de los métodos de tono dirigido (Fase B4)
# -----------------------------------------------------------------------------
# Compara cuatro métodos contra etiquetas humanas en dos conjuntos:
#
#   Conjuntos de evaluación
#     A. Muestra colombiana: 150 pares título–actor etiquetados por Sara con el
#        libro de códigos v2 (datos/tono/etiquetado_manual.xlsx).
#     B. Conjunto argentino (Pérez, Alves Salgueiro et al., 2023), partición
#        de prueba. pysentimiento se entrenó con la partición de entrenamiento,
#        así que solo la de prueba sirve para evaluarlo sin ventaja.
#
#   Métodos
#     1. Léxico del curso (positive_words_es / negative_words_es): cuenta
#        palabras positivas menos negativas en todo el título. No es dirigido:
#        es la línea base del curso.
#     2. pysentimiento, modelo de tono dirigido (vía reticulate).
#     3. Claude Haiku 5.5 con el libro de códigos como instrucciones.
#     4. Claude Sonnet 5.5 con el mismo libro de códigos.
#
#   Los modelos reciben el título ORIGINAL (sin [ACTOR]/[OTRO]) y el nombre del
#   actor, igual que en la clasificación final de la Fase B5.
#
# Requisitos
#   - Abrir el proyecto con Proyecto.Rproj.
#   - ANTHROPIC_API_KEY en .Renviron (nunca en este archivo).
#   - Paquetes: dplyr, stringr, readr, readxl, tidyr, purrr, ellmer, reticulate.
#
# Caché
#   Cada predicción se guarda en datos/tono/validacion_cache.csv. Si el script
#   se interrumpe, al correrlo de nuevo solo calcula lo que falta, sin volver a
#   pagar llamadas a la API.
#
# Resultados
#   datos/tono/validacion_predicciones.csv  -> una fila por par y método
#   datos/tono/validacion_metricas.csv      -> exactitud, F1, kappa por método
# =============================================================================

library(dplyr)
library(stringr)
library(readr)
library(readxl)
library(tidyr)
library(purrr)
library(ellmer)
library(reticulate)

set.seed(2026)
dir.create("datos/tono", showWarnings = FALSE, recursive = TRUE)

ruta_cache <- "datos/tono/validacion_cache.csv"
etiquetas  <- c("NEG", "NEU", "POS")

# -----------------------------------------------------------------------------
# 1. Muestra colombiana: etiquetas de Sara + clave
# -----------------------------------------------------------------------------
# Recupera el texto exacto con el que el título nombra al actor, comparando el
# título enmascarado con el original: cada [ACTOR] u [OTRO] se convierte en un
# grupo de captura y los demás fragmentos deben coincidir literalmente.
extraer_mencion <- function(titulo, titulo_oculto, actor) {
  partes  <- str_split(titulo_oculto, "\\[ACTOR\\]|\\[OTRO\\]")[[1]]
  marcas  <- str_extract_all(titulo_oculto, "\\[ACTOR\\]|\\[OTRO\\]")[[1]]
  if (length(marcas) == 0) return(actor)
  patron  <- paste0("^", str_escape(partes[1]))
  for (k in seq_along(marcas)) {
    patron <- paste0(patron, "(.+?)", str_escape(partes[k + 1]))
  }
  patron  <- paste0(patron, "$")
  m <- str_match(titulo, regex(patron, dotall = TRUE))
  if (is.na(m[1, 1])) return(actor)
  m[1, 1 + which(marcas == "[ACTOR]")[1]]
}

manual <- read_excel("datos/tono/etiquetado_manual.xlsx") |>
  mutate(etiqueta = str_to_upper(str_trim(etiqueta)),
         dudoso   = !is.na(dudoso) & str_trim(as.character(dudoso)) != "")

clave <- read_csv("datos/tono/etiquetado_clave.csv", show_col_types = FALSE)

colombia <- clave |>
  inner_join(manual |> select(n, etiqueta, dudoso), by = "n") |>
  mutate(mencion = pmap_chr(list(titulo, titulo_oculto, actor), extraer_mencion)) |>
  transmute(conjunto = "Colombia",
            par      = as.character(n),
            titulo, actor, mencion,
            humano   = etiqueta, dudoso)

stopifnot(nrow(colombia) == 150, all(colombia$humano %in% etiquetas))

# -----------------------------------------------------------------------------
# 2. Conjunto argentino, partición de prueba (Hugging Face)
# -----------------------------------------------------------------------------
Sys.setenv(RETICULATE_PYTHON = "managed")
py_require(c("pysentimiento", "datasets"))

ruta_arg <- "datos/tono/argentina_prueba.csv"
if (!file.exists(ruta_arg)) {
  hf <- import("datasets")
  prueba <- hf$load_dataset("pysentimiento/spanish-targeted-sentiment-headlines",
                            split = "test")$to_pandas()
  write_csv(as_tibble(prueba), ruta_arg)
}

argentina <- read_csv(ruta_arg, show_col_types = FALSE) |>
  mutate(par = paste(id_noticia, target, sep = "|")) |>
  distinct(par, .keep_all = TRUE) |>
  transmute(conjunto = "Argentina",
            par, titulo,
            actor   = target,
            mencion = target,
            humano  = etiquetas[label + 1],   # 0 = NEG, 1 = NEU, 2 = POS
            dudoso  = FALSE)

cat("Pares argentinos (prueba):", nrow(argentina), "\n")
print(count(argentina, humano))

pares <- bind_rows(colombia, argentina)

# -----------------------------------------------------------------------------
# 3. Caché de predicciones
# -----------------------------------------------------------------------------
cache <- if (file.exists(ruta_cache)) {
  read_csv(ruta_cache, col_types = cols(.default = col_character()))
} else {
  tibble(conjunto = character(), par = character(),
         metodo = character(), prediccion = character())
}

guardar_cache <- function(nuevas) {
  cache <<- bind_rows(cache, nuevas) |>
    distinct(conjunto, par, metodo, .keep_all = TRUE)
  write_csv(cache, ruta_cache)
}

pendientes <- function(metodo_actual) {
  pares |> anti_join(cache |> filter(metodo == metodo_actual),
                     by = c("conjunto", "par"))
}

# -----------------------------------------------------------------------------
# 4. Método 1: léxico del curso (no dirigido)
# -----------------------------------------------------------------------------
# Mismos archivos y misma limpieza que la sección de sentimiento del curso.
leer_lexico <- function(ruta) {
  read_lines(ruta) |> str_trim() |> str_remove('^"') |> str_remove('"$') |>
    str_to_lower() |> discard(~ .x == "") |> unique()
}
lex_pos <- leer_lexico("datos/lexicos/positive_words_es.txt")
lex_neg <- leer_lexico("datos/lexicos/negative_words_es.txt")

tono_lexico <- function(titulo) {
  palabras <- str_extract_all(str_to_lower(titulo), "[[:alpha:]]+")[[1]]
  puntaje  <- sum(palabras %in% lex_pos) - sum(palabras %in% lex_neg)
  if (puntaje > 0) "POS" else if (puntaje < 0) "NEG" else "NEU"
}

faltan <- pendientes("lexico")
if (nrow(faltan) > 0) {
  guardar_cache(faltan |>
    transmute(conjunto, par, metodo = "lexico",
              prediccion = map_chr(titulo, tono_lexico)))
}

# -----------------------------------------------------------------------------
# 5. Método 2: pysentimiento (tono dirigido)
# -----------------------------------------------------------------------------
faltan <- pendientes("pysentimiento")
if (nrow(faltan) > 0) {
  pys <- import("pysentimiento")
  analizador <- pys$create_analyzer(task = "targeted_sentiment", lang = "es")
  salidas <- analizador$predict(as.list(faltan$titulo),
                                target = as.list(faltan$mencion))
  guardar_cache(faltan |>
    transmute(conjunto, par, metodo = "pysentimiento",
              prediccion = vapply(salidas, function(s) s$output, character(1))))
}

# -----------------------------------------------------------------------------
# 6. Métodos 3 y 4: Claude con el libro de códigos v2
# -----------------------------------------------------------------------------
# Las instrucciones son las reglas del libro de códigos, redactadas para un
# título sin máscara y sin referencia a un país, para poder aplicarlas también
# al conjunto argentino.
source("R/tono_comun.R", encoding = "UTF-8")   # instrucciones, consulta(), leer_etiqueta()

# Clasifica en bloques de 25 y guarda la caché después de cada bloque.
# Usa llamadas en paralelo si la versión de ellmer lo permite; si no, o si un
# bloque falla, las hace una por una.
clasificar_llm <- function(modelo, nombre_metodo, tam_bloque = 25) {
  faltan <- pendientes(nombre_metodo)
  if (nrow(faltan) == 0) return(invisible())
  cat("\n", nombre_metodo, ": ", nrow(faltan), " pares por clasificar\n", sep = "")

  chat_base <- chat_anthropic(model = modelo, system_prompt = instrucciones,
                              echo = "none")
  hay_paralelo <- exists("parallel_chat_text", envir = asNamespace("ellmer"))
  bloques <- split(seq_len(nrow(faltan)), ceiling(seq_len(nrow(faltan)) / tam_bloque))

  for (b in bloques) {
    lote  <- faltan[b, ]
    textos <- pmap_chr(list(lote$titulo, lote$actor, lote$mencion), consulta)

    respuestas <- NULL
    if (hay_paralelo) {
      respuestas <- tryCatch(
        ellmer::parallel_chat_text(chat_base, as.list(textos), max_active = 5),
        error = function(e) NULL
      )
    }
    if (is.null(respuestas)) {
      respuestas <- map_chr(textos, function(t) {
        tryCatch(chat_base$clone()$chat(t), error = function(e) NA_character_)
      })
    }

    guardar_cache(lote |>
      transmute(conjunto, par, metodo = nombre_metodo,
                prediccion = leer_etiqueta(respuestas)) |>
      filter(!is.na(prediccion)))   # los fallos quedan pendientes para la próxima
    cat("  guardados", max(b), "de", nrow(faltan), "\n")
  }
}

clasificar_llm("claude-haiku-5-5",  "haiku")
clasificar_llm("claude-sonnet-5-5", "sonnet")

# -----------------------------------------------------------------------------
# 7. Predicciones y métricas
# -----------------------------------------------------------------------------
metodos <- c("lexico", "pysentimiento", "haiku", "sonnet")

predicciones <- pares |>
  select(conjunto, par, actor, mencion, titulo, humano, dudoso) |>
  inner_join(cache, by = c("conjunto", "par")) |>
  mutate(metodo = factor(metodo, levels = metodos))

write_csv(predicciones, "datos/tono/validacion_predicciones.csv")

# Métricas para tres clases: exactitud, F1 por clase, F1 macro y kappa de Cohen
metricas <- function(verdad, pred) {
  verdad <- factor(verdad, levels = etiquetas)
  pred   <- factor(pred,   levels = etiquetas)
  m  <- table(verdad, pred)
  n  <- sum(m)
  f1 <- sapply(etiquetas, function(k) {
    p <- m[k, k] / sum(m[, k]); r <- m[k, k] / sum(m[k, ])
    if (is.nan(p) || is.nan(r) || p + r == 0) 0 else 2 * p * r / (p + r)
  })
  po <- sum(diag(m)) / n
  pe <- sum(rowSums(m) * colSums(m)) / n^2
  tibble(n = n, exactitud = po, f1_macro = mean(f1),
         f1_NEG = f1[["NEG"]], f1_NEU = f1[["NEU"]], f1_POS = f1[["POS"]],
         kappa = (po - pe) / (1 - pe))
}

# Intervalo bootstrap al 95 % para el F1 macro (1000 remuestreos)
ic_f1 <- function(verdad, pred, B = 1000) {
  q <- quantile(replicate(B, {
    i <- sample.int(length(verdad), replace = TRUE)
    metricas(verdad[i], pred[i])$f1_macro
  }), c(0.025, 0.975))
  tibble(f1_ic_inf = q[[1]], f1_ic_sup = q[[2]])
}

calcular <- function(datos) {
  datos |>
    group_by(conjunto, metodo) |>
    group_modify(~ bind_cols(metricas(.x$humano, .x$prediccion),
                             ic_f1(.x$humano, .x$prediccion))) |>
    ungroup()
}

set.seed(2026)
tabla <- bind_rows(
  calcular(predicciones) |> mutate(subconjunto = "todos"),
  calcular(predicciones |> filter(conjunto == "Colombia", !dudoso)) |>
    mutate(subconjunto = "sin dudosos")
) |>
  relocate(subconjunto, .after = conjunto) |>
  arrange(desc(conjunto), subconjunto, metodo)

write_csv(tabla, "datos/tono/validacion_metricas.csv")

options(pillar.sigfig = 3)
print(tabla, n = Inf, width = Inf)

# Matrices de confusión (filas = etiqueta humana, columnas = predicción)
for (cj in c("Colombia", "Argentina")) {
  for (mt in metodos) {
    d <- filter(predicciones, conjunto == cj, metodo == mt)
    cat("\n==", cj, "|", mt, "==\n")
    print(table(humano     = factor(d$humano,     levels = etiquetas),
                prediccion = factor(d$prediccion, levels = etiquetas)))
  }
}

# Distribución de etiquetas por método en la muestra colombiana
predicciones |>
  filter(conjunto == "Colombia") |>
  count(metodo, prediccion) |>
  pivot_wider(names_from = prediccion, values_from = n, values_fill = 0) |>
  bind_rows(count(colombia, humano) |>
              pivot_wider(names_from = humano, values_from = n) |>
              mutate(metodo = factor("humano"))) |>
  print()

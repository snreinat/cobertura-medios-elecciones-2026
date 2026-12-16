# =============================================================================
# Validación en la segunda ronda de etiquetado (Fase B4b)
# -----------------------------------------------------------------------------
# 1. Consistencia intra-codificador: 30 pares de la primera ronda etiquetados
#    de nuevo por la misma persona, sin ver la primera etiqueta.
# 2. Evaluación de Claude Sonnet 5.5 y Haiku 5.5 en los 100 pares NUEVOS, que
#    no se usaron para diseñar ni revisar las instrucciones (R/tono_comun.R).
#
# Requisitos: proyecto abierto con Proyecto.Rproj y ANTHROPIC_API_KEY en .Renviron.
# Caché: datos/tono/validacion_2_cache.csv (no se vuelve a pagar lo ya clasificado).
# Resultados:
#   datos/tono/validacion_2_predicciones.csv
#   datos/tono/validacion_2_metricas.csv
# =============================================================================

library(dplyr)
library(stringr)
library(readr)
library(readxl)
library(tidyr)
library(purrr)
library(ellmer)

set.seed(2026)
etiquetas <- c("NEG", "NEU", "POS")
source("R/tono_comun.R", encoding = "UTF-8")   # instrucciones, consulta(), leer_etiqueta()

# -----------------------------------------------------------------------------
# Métricas (las mismas de R/tono_validacion.R)
# -----------------------------------------------------------------------------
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

# Intervalo bootstrap al 95 % para una métrica (1000 remuestreos)
ic_boot <- function(verdad, pred, metrica, B = 1000) {
  q <- quantile(replicate(B, {
    i <- sample.int(length(verdad), replace = TRUE)
    metricas(verdad[i], pred[i])[[metrica]]
  }), c(0.025, 0.975), na.rm = TRUE)
  tibble(ic_inf = q[[1]], ic_sup = q[[2]])
}

# -----------------------------------------------------------------------------
# 1. Datos de la segunda ronda
# -----------------------------------------------------------------------------
extraer_mencion <- function(titulo, titulo_oculto, actor) {
  partes <- str_split(titulo_oculto, "\\[ACTOR\\]|\\[OTRO\\]")[[1]]
  marcas <- str_extract_all(titulo_oculto, "\\[ACTOR\\]|\\[OTRO\\]")[[1]]
  if (length(marcas) == 0) return(actor)
  patron <- paste0("^", str_escape(partes[1]))
  for (k in seq_along(marcas)) {
    patron <- paste0(patron, "(.+?)", str_escape(partes[k + 1]))
  }
  m <- str_match(titulo, regex(paste0(patron, "$"), dotall = TRUE))
  if (is.na(m[1, 1])) return(actor)
  m[1, 1 + which(marcas == "[ACTOR]")[1]]
}

leer_hoja <- function(ruta) {
  read_excel(ruta) |>
    mutate(etiqueta = str_to_upper(str_trim(etiqueta)),
           dudoso   = !is.na(dudoso) & str_trim(as.character(dudoso)) != "")
}

clave_2  <- read_csv("datos/tono/etiquetado_clave_2.csv", show_col_types = FALSE)
ronda_2  <- leer_hoja("datos/tono/etiquetado_manual_2.xlsx")
ronda_1  <- leer_hoja("datos/tono/etiquetado_manual.xlsx")

stopifnot(all(ronda_2$etiqueta %in% etiquetas))

# -----------------------------------------------------------------------------
# 2. Consistencia intra-codificador (30 pares repetidos)
# -----------------------------------------------------------------------------
repetidos <- clave_2 |>
  filter(tipo == "repetido") |>
  inner_join(ronda_2 |> select(n, ronda_2 = etiqueta), by = "n") |>
  inner_join(ronda_1 |> select(n_ronda_1 = n, ronda_1 = etiqueta), by = "n_ronda_1")

cat("\n== Consistencia intra-codificador (", nrow(repetidos), "pares) ==\n")
print(table(ronda_1 = repetidos$ronda_1, ronda_2 = repetidos$ronda_2))
intra <- bind_cols(metricas(repetidos$ronda_1, repetidos$ronda_2) |> select(n, exactitud, kappa),
                   ic_boot(repetidos$ronda_1, repetidos$ronda_2, "kappa"))
print(intra)

# -----------------------------------------------------------------------------
# 3. Clasificación de los 100 pares nuevos
# -----------------------------------------------------------------------------
nuevos <- clave_2 |>
  filter(tipo == "nuevo") |>
  inner_join(ronda_2 |> select(n, humano = etiqueta, dudoso), by = "n") |>
  mutate(par = as.character(n),
         mencion = pmap_chr(list(titulo, titulo_oculto, actor), extraer_mencion))

ruta_cache <- "datos/tono/validacion_2_cache.csv"
cache <- if (file.exists(ruta_cache)) {
  read_csv(ruta_cache, col_types = cols(.default = col_character()))
} else {
  tibble(par = character(), metodo = character(), prediccion = character())
}

clasificar <- function(modelo, nombre_metodo) {
  faltan <- nuevos |> anti_join(cache |> filter(metodo == nombre_metodo), by = "par")
  if (nrow(faltan) == 0) return(invisible())
  cat("\n", nombre_metodo, ": ", nrow(faltan), " pares por clasificar\n", sep = "")
  chat_base <- chat_anthropic(model = modelo, system_prompt = instrucciones, echo = "none")
  textos <- pmap_chr(list(faltan$titulo, faltan$actor, faltan$mencion), consulta)
  respuestas <- map_chr(textos, function(t) {
    tryCatch(chat_base$clone()$chat(t), error = function(e) NA_character_)
  })
  cache <<- bind_rows(cache, tibble(par = faltan$par, metodo = nombre_metodo,
                                    prediccion = leer_etiqueta(respuestas))) |>
    filter(!is.na(prediccion)) |>
    distinct(par, metodo, .keep_all = TRUE)
  write_csv(cache, ruta_cache)
}

clasificar("claude-sonnet-5-5", "sonnet")
clasificar("claude-haiku-5-5",  "haiku")

predicciones <- nuevos |>
  select(par, actor, mencion, titulo, humano, dudoso) |>
  inner_join(cache, by = "par")
write_csv(predicciones, "datos/tono/validacion_2_predicciones.csv")

# -----------------------------------------------------------------------------
# 4. Métricas en los pares nuevos
# -----------------------------------------------------------------------------
calcular <- function(datos, nombre) {
  datos |>
    group_by(metodo) |>
    group_modify(~ bind_cols(metricas(.x$humano, .x$prediccion),
                             ic_boot(.x$humano, .x$prediccion, "f1_macro") |>
                               rename(f1_ic_inf = ic_inf, f1_ic_sup = ic_sup))) |>
    ungroup() |>
    mutate(subconjunto = nombre, .before = 1)
}

set.seed(2026)
tabla <- bind_rows(
  calcular(predicciones, "todos"),
  calcular(predicciones |> filter(!dudoso), "sin dudosos")
)
write_csv(bind_rows(tabla, intra |> mutate(subconjunto = "intra-codificador",
                                           metodo = "humano", .before = 1)),
          "datos/tono/validacion_2_metricas.csv")

options(pillar.sigfig = 3)
cat("\n== Pares nuevos ==\n")
print(tabla, width = Inf)

for (mt in c("sonnet", "haiku")) {
  d <- filter(predicciones, metodo == mt)
  cat("\n==", mt, "==\n")
  print(table(humano     = factor(d$humano,     levels = etiquetas),
              prediccion = factor(d$prediccion, levels = etiquetas)))
}

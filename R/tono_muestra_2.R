# =============================================================================
# Segunda ronda de etiquetado manual del tono (Fase B4b)
# -----------------------------------------------------------------------------
# Genera una hoja con 130 pares título–actor, en orden aleatorio:
#   - 100 pares NUEVOS (conjunto de prueba): 3 por cada uno de los 30 actores
#     más 10 al azar. Excluye los 20 del piloto y los 150 de la primera ronda.
#     Sirven para evaluar el prompt ajustado sin usar los mismos datos con los
#     que se ajustó.
#   - 30 pares REPETIDOS de la primera ronda, con el mismo título enmascarado.
#     Sirven para medir la consistencia intra-codificador (kappa entre la
#     primera y la segunda etiqueta de la misma persona).
# La hoja no indica cuáles son repetidos.
#
# Archivos:
#   - datos/tono/etiquetado_manual_2.xlsx -> hoja para etiquetar (sin nombres)
#   - datos/tono/etiquetado_clave_2.csv   -> clave (NO abrir antes de etiquetar)
# =============================================================================

library(dplyr)
library(stringr)
library(stringi)
library(readr)
library(tidyr)
library(writexl)

ruta_hoja  <- "datos/tono/etiquetado_manual_2.xlsx"
ruta_clave <- "datos/tono/etiquetado_clave_2.csv"

# No sobrescribir si la hoja ya existe (puede estar etiquetada)
if (file.exists(ruta_hoja)) {
  stop("La hoja ", ruta_hoja, " ya existe y no se sobrescribe.", call. = FALSE)
}

# 1. Reconstruir los objetos del documento principal
source("R/cargar_datos.R", encoding = "UTF-8")   # datos del Rmd, sin las secciones de resultados
source("R/tono_mascara.R", encoding = "UTF-8")

# 2. Pares de la red y pares ya usados
piloto   <- read_csv("datos/tono/piloto_20.csv", show_col_types = FALSE)
ronda_1  <- read_csv("datos/tono/etiquetado_clave.csv", show_col_types = FALSE)

pares <- menciones |>
  filter(actor %in% actores_red$actor) |>
  distinct(id, actor, .keep_all = TRUE) |>
  left_join(catalogo |> select(id, titulo, titulo_norm), by = "id")

# 3. Pares nuevos: 3 por actor + 10 al azar
set.seed(2027)
disponibles <- pares |>
  anti_join(piloto  |> select(id, actor), by = c("id", "actor")) |>
  anti_join(ronda_1 |> select(id, actor), by = c("id", "actor"))

nuevos <- disponibles |>
  group_by(actor) |>
  slice_sample(n = 3) |>
  ungroup()

nuevos <- bind_rows(
  nuevos,
  disponibles |>
    anti_join(nuevos |> select(id, actor), by = c("id", "actor")) |>
    slice_sample(n = 10)
)

nuevos$titulo_oculto <- mapply(enmascarar, nuevos$titulo, nuevos$titulo_norm,
                               nuevos$actor, USE.NAMES = FALSE) |>
  limpiar_mascara()

nuevos <- nuevos |>
  transmute(tipo = "nuevo", n_ronda_1 = NA_integer_,
            id, medio, fecha, actor, titulo, titulo_oculto)

# 4. Pares repetidos: 30 de la primera ronda que el diccionario corregido
#    sigue detectando, con el mismo título enmascarado que ya se etiquetó
repetidos <- ronda_1 |>
  semi_join(pares |> select(id, actor), by = c("id", "actor")) |>
  slice_sample(n = 30) |>
  transmute(tipo = "repetido", n_ronda_1 = as.integer(n),
            id, medio, fecha = as.Date(fecha), actor, titulo, titulo_oculto)

# 5. Mezclar, numerar y guardar
muestra <- bind_rows(nuevos, repetidos) |>
  slice_sample(prop = 1) |>
  mutate(n = row_number(), .before = 1)

write_xlsx(
  muestra |> transmute(n, titulo = titulo_oculto,
                       etiqueta = "", dudoso = "", comentario = ""),
  ruta_hoja
)
write_csv(muestra, ruta_clave)

cat("Pares en la hoja:", nrow(muestra), "\n")
print(count(muestra, tipo))
cat("Pares con el actor oculto:", sum(str_detect(muestra$titulo_oculto, fixed("[ACTOR]"))), "\n")

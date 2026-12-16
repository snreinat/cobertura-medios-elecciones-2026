# =============================================================================
# Muestra para el etiquetado manual del tono (Fase B3)
# -----------------------------------------------------------------------------
# Selecciona 150 pares título–actor (5 por cada uno de los 30 actores de la red),
# excluye los 20 pares del piloto, oculta los nombres de los actores y genera:
#   - datos/tono/etiquetado_manual.xlsx  -> hoja para etiquetar (sin nombres)
#   - datos/tono/etiquetado_clave.csv    -> clave para unir las etiquetas
#                                           con el actor y el artículo
# Los primeros 50 pares (columna n <= 50) son la submuestra para la segunda
# persona que etiqueta.
# =============================================================================

library(dplyr)
library(stringr)
library(stringi)
library(readr)
library(tidyr)
library(writexl)

# 1. Reconstruir los objetos del documento principal
codigo <- knitr::purl("redes - proyecto - sara reina.Rmd", output = tempfile(fileext = ".R"),
                      quiet = TRUE)
source(codigo, encoding = "UTF-8")

# 2. Pares título–actor de la red, sin los del piloto
piloto <- read_csv("datos/tono/piloto_20.csv", show_col_types = FALSE)

pares <- menciones |>
  filter(actor %in% actores_red$actor) |>
  anti_join(piloto |> select(id, actor), by = c("id", "actor")) |>
  left_join(catalogo |> select(id, titulo, titulo_norm), by = "id")

# 3. Muestra estratificada: 5 pares por actor, en orden aleatorio
set.seed(2026)
muestra <- pares |>
  group_by(actor) |>
  slice_sample(n = 5) |>
  ungroup() |>
  slice_sample(prop = 1) |>
  mutate(n = row_number())

# 4. Ocultar nombres
# Posición de cada carácter del título normalizado en el título original
# (la normalización puede cambiar longitudes, p. ej. "…" -> "...")
mapa_posiciones <- function(titulo) {
  caracteres <- strsplit(titulo, "")[[1]]
  largo_norm <- nchar(stri_trans_general(str_to_lower(caracteres), "Latin-ASCII"))
  rep(seq_along(caracteres), largo_norm)
}

# Patrones para ocultar: los del diccionario más el apodo "Tigre" en cualquier forma
# (p. ej., "del Tigre"), que el diccionario solo detecta como "el Tigre"
patrones_mascara <- bind_rows(
  diccionario |> select(actor, patron),
  tibble(actor = "Abelardo de la Espriella", patron = "\\btigre\\b")
)

# Reemplaza en el título original todas las menciones de actores del diccionario:
# el actor evaluado por [ACTOR] y los demás por [OTRO]
enmascarar <- function(titulo, titulo_norm, actor_objetivo) {
  mapa <- mapa_posiciones(titulo)
  tramos <- lapply(seq_len(nrow(patrones_mascara)), function(k) {
    loc <- str_locate_all(titulo_norm, regex(patrones_mascara$patron[k]))[[1]]
    if (nrow(loc) == 0) return(NULL)
    data.frame(inicio = mapa[loc[, 1]], fin = mapa[loc[, 2]],
               etiqueta = ifelse(patrones_mascara$actor[k] == actor_objetivo, "[ACTOR]", "[OTRO]"))
  })
  tramos <- bind_rows(tramos)
  if (nrow(tramos) == 0) return(titulo)
  # Une tramos superpuestos (p. ej., "Abelardo de la Espriella" y "Espriella")
  tramos <- tramos |> arrange(inicio, desc(fin))
  resultado <- titulo
  ultimo_inicio <- Inf
  for (i in rev(seq_len(nrow(tramos)))) {
    if (tramos$fin[i] >= ultimo_inicio) next
    resultado <- paste0(substr(resultado, 1, tramos$inicio[i] - 1),
                        tramos$etiqueta[i],
                        substr(resultado, tramos$fin[i] + 1, nchar(resultado)))
    ultimo_inicio <- tramos$inicio[i]
  }
  resultado
}

# Nombres y segundos apellidos que pueden quedar pegados a la máscara
# (p. ej., "Aida [ACTOR]", "[ACTOR] Vélez", "[ACTOR] de la [ACTOR]")
nombres_extra <- c(
  unlist(str_split(c(diccionario$actor, "Abelardo de la Espriella"), " ")),
  "Castro", "Vélez", "Calle", "Urrego", "Laserna", "Valderrama", "Hernández",
  "Montealegre", "Abondano", "Vivas", "Arango", "Jaramillo", "Omar", "Urrutia",
  "Londoño", "Turbay", "Gaviria", "Lleras"
)
nombres_extra <- setdiff(unique(nombres_extra), c("de", "la", "De", "La"))
# Incluye también las variantes sin tilde (p. ej., "Ivan")
nombres_extra <- unique(c(nombres_extra, stri_trans_general(nombres_extra, "Latin-ASCII")))
patron_nombres <- paste0("(", paste(nombres_extra, collapse = "|"), ")")

limpiar_mascara <- function(x) {
  repeat {
    y <- x |>
      # "Abelardo [ACTOR]" -> "[ACTOR]"
      str_replace_all(paste0("\\b", patron_nombres, "\\s+(\\[(ACTOR|OTRO)\\])"), "\\2") |>
      # "[ACTOR] Vélez" -> "[ACTOR]"
      str_replace_all(paste0("(\\[(ACTOR|OTRO)\\])\\s+", patron_nombres, "\\b"), "\\1") |>
      # "[ACTOR] de la [ACTOR]" -> "[ACTOR]"
      str_replace_all("\\[(ACTOR|OTRO)\\] [Dd]e [Ll]a \\[\\1\\]", "[\\1]") |>
      # "De la [ACTOR]" -> "[ACTOR]"
      str_replace_all("\\b[Dd]e [Ll]a (\\[(ACTOR|OTRO)\\])", "\\1")
    if (identical(y, x)) break
    x <- y
  }
  x
}

muestra$titulo_oculto <- mapply(enmascarar, muestra$titulo, muestra$titulo_norm,
                                muestra$actor, USE.NAMES = FALSE) |>
  limpiar_mascara()

# 5. Guardar la hoja para etiquetar y la clave
dir.create("datos/tono", showWarnings = FALSE, recursive = TRUE)

# La hoja de la primera persona no se sobrescribe si ya existe (ya está etiquetada)
if (!file.exists("datos/tono/etiquetado_manual.xlsx")) {
  write_xlsx(
    muestra |>
      transmute(n, titulo = titulo_oculto,
                etiqueta = "", dudoso = "", comentario = ""),
    "datos/tono/etiquetado_manual.xlsx"
  )
}

# Hoja para la segunda persona: solo los pares 1 a 50
write_xlsx(
  muestra |>
    filter(n <= 50) |>
    transmute(n, titulo = titulo_oculto,
              etiqueta = "", dudoso = "", comentario = ""),
  "datos/tono/etiquetado_segunda_persona.xlsx"
)

write_csv(muestra |> select(n, id, medio, fecha, actor, titulo, titulo_oculto),
          "datos/tono/etiquetado_clave.csv")

cat("Pares en la muestra:", nrow(muestra), "\n")
cat("Pares con el actor oculto:", sum(str_detect(muestra$titulo_oculto, fixed("[ACTOR]"))), "\n")

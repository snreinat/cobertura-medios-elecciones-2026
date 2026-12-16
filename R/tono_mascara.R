# =============================================================================
# Funciones para ocultar los nombres de los actores en los títulos
# -----------------------------------------------------------------------------
# Funciones de R/tono_muestra.R (Fase B3), separadas para reutilizarlas en la
# segunda ronda de etiquetado (R/tono_muestra_2.R). Se agregaron patrones de
# ocultamiento para nombres que en la primera ronda podían quedar visibles.
# Requiere que `diccionario` exista (se crea al ejecutar redes - proyecto - sara reina.Rmd).
# =============================================================================

# Posición de cada carácter del título normalizado en el título original
# (la normalización puede cambiar longitudes, p. ej. "…" -> "...")
mapa_posiciones <- function(titulo) {
  caracteres <- strsplit(titulo, "")[[1]]
  largo_norm <- nchar(stri_trans_general(str_to_lower(caracteres), "Latin-ASCII"))
  rep(seq_along(caracteres), largo_norm)
}

# Patrones para ocultar: los del diccionario más formas que el diccionario no
# detecta pero que delatan al actor si quedan visibles:
#   - el apodo "Tigre" en cualquier forma (p. ej., "del Tigre");
#   - apellidos que el diccionario solo detecta con el nombre completo
#     ("Quintero", "Restrepo");
#   - "Quilcué" pegado a otra palabra en títulos mal formados.
# Ocultar de más no afecta: solo cambia un nombre por [OTRO] o [ACTOR].
patrones_mascara <- bind_rows(
  diccionario |> select(actor, patron),
  tibble(actor  = c("Abelardo de la Espriella", "Daniel Quintero",
                    "José Manuel Restrepo", "Aida Quilcué"),
         patron = c("\\btigre\\b", "\\bquintero\\b", "\\brestrepo\\b", "\\bquilcue"))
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

# =============================================================================
# Elementos comunes del tono dirigido con Claude
# -----------------------------------------------------------------------------
# Lo usan R/tono_validacion.R (Fase B4) y R/tono_clasificacion.R (Fase B5),
# para que la clasificación final use exactamente las mismas instrucciones que
# se validaron contra las etiquetas humanas.
#
# Las instrucciones son las reglas del libro de códigos v2
# (docs/libro_codigos_tono.md), redactadas para un título sin máscara.
# =============================================================================

instrucciones <- paste(
  "Eres un codificador de contenido periodístico. Recibirás el título de una",
  "noticia política en español y el nombre de un actor político (una persona o",
  "una agrupación) mencionado en ese título. Clasifica cómo presenta el título",
  "a ESE actor. Se mide el tono de la cobertura, no la intención del medio ni",
  "tu opinión sobre el actor.",
  "",
  "Etiquetas:",
  "- POS: el título presenta al actor de forma favorable (logros, victorias,",
  "  ventaja en encuestas, apoyos que RECIBE, elogios, defensa por parte de otros).",
  "- NEG: el título presenta al actor de forma desfavorable (críticas,",
  "  acusaciones, ataques, escándalos, derrotas, procesos judiciales o",
  "  disciplinarios, problemas de personas o entidades a su cargo).",
  "- NEU: el título menciona al actor de forma informativa, sin carga",
  "  favorable ni desfavorable hacia él.",
  "",
  "Reglas para casos difíciles:",
  "1. Si el título cita a otro actor atacando o criticando al actor indicado,",
  "   el tono hacia el actor indicado es NEG.",
  "2. Quien RECIBE un apoyo es POS. Quien ANUNCIA que apoya a otro es NEU,",
  "   salvo que el título valore ese apoyo.",
  "3. Denuncias, investigaciones, imputaciones, suspensiones o sentencias",
  "   pendientes contra el actor son NEG, aunque no haya condena.",
  "4. Un escándalo de un funcionario o entidad que el título vincula con el",
  "   actor es NEG hacia el actor.",
  "5. Si el actor es quien critica o advierte, el tono hacia él es NEU, salvo",
  "   que el título presente su crítica como un acierto o como un exabrupto.",
  "6. Evalúa solo el tono hacia el actor indicado; el tono general del título",
  "   o hacia otros actores no cuenta.",
  "7. Si hay elementos favorables y desfavorables, elige el predominante; si",
  "   están equilibrados, NEU.",
  "8. Si el título solo reporta lo que el actor dice, propone, advierte o",
  "   denuncia, sin valorarlo, es NEU, aunque lo que dice sea favorable o",
  "   desfavorable a algo o a alguien. Solo es POS o NEG si el título usa",
  "   lenguaje valorativo sobre el actor. No juzgues si la postura del actor",
  "   es buena o mala.",
  "",
  "Responde únicamente con una etiqueta: POS, NEG o NEU.",
  sep = "\n"
)

consulta <- function(titulo, actor, mencion) {
  if (identical(actor, mencion)) {
    sprintf("Título: %s\nActor: %s", titulo, actor)
  } else {
    sprintf("Título: %s\nActor: %s (aparece en el título como \"%s\")",
            titulo, actor, mencion)
  }
}

leer_etiqueta <- function(respuesta) {
  str_extract(str_to_upper(respuesta), "POS|NEG|NEU")
}

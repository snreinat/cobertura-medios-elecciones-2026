# Libro de códigos: tono dirigido en títulos de prensa

## Unidad de análisis

Un par **título–actor**: el título de un artículo y uno de los actores políticos que menciona. En la hoja de etiquetado, el actor evaluado aparece como `[ACTOR]` y los demás actores del diccionario como `[OTRO]`.

## Pregunta

¿Cómo presenta el título a `[ACTOR]`?

Se mide el **tono de la cobertura**, es decir, cómo el título presenta al actor, y no la intención del medio ni la opinión de quien etiqueta.

## Etiquetas

| Etiqueta | Definición | Ejemplos de situaciones |
|---|---|---|
| **POS** | El título presenta al actor de forma favorable | Logros, victorias, ventaja en encuestas, apoyos o adhesiones que **recibe**, elogios, felicitaciones, defensa por parte de otros |
| **NEG** | El título presenta al actor de forma desfavorable | Críticas, acusaciones, ataques (aunque provengan de un tercero citado), escándalos, derrotas, procesos judiciales o disciplinarios en curso, problemas de personas o entidades a su cargo cuando el título lo vincula con ellas |
| **NEU** | El título menciona al actor de forma informativa, sin carga favorable ni desfavorable hacia él | Anuncios, agenda, declaraciones propias sin carga evaluativa sobre él, menciones incidentales |

## Reglas para casos difíciles

1. **Críticas de terceros.** Si el título cita a otro actor atacando a `[ACTOR]`, el tono hacia `[ACTOR]` es **NEG**, aunque el medio solo esté reportando la cita.
2. **Anunciar un apoyo.** Quien **recibe** el apoyo queda **POS**. Quien **anuncia** que apoya a otro queda **NEU**, salvo que el título valore ese apoyo.
3. **Procesos judiciales o disciplinarios.** Denuncias, investigaciones, imputaciones, suspensiones o sentencias pendientes contra `[ACTOR]` son **NEG**, aunque no haya condena.
4. **Personas o entidades a cargo.** Un escándalo de un funcionario o entidad que el título vincula con `[ACTOR]` (por ejemplo, "la Alcaldía de `[ACTOR]`") es **NEG** hacia `[ACTOR]`.
5. **El actor critica a otro.** Si `[ACTOR]` es quien critica o advierte, el tono hacia `[ACTOR]` es **NEU**, salvo que el título presente su crítica de forma valorativa (por ejemplo, como un acierto o como un exabrupto).
6. **Solo hacia el actor indicado.** El tono del título en general, o hacia otros actores, no cuenta.
7. **Casos mixtos.** Si hay elementos favorables y desfavorables hacia `[ACTOR]`, se elige el predominante. Si están equilibrados, **NEU**.
8. **Declaraciones y propuestas propias.** Si el título solo reporta lo que `[ACTOR]` dice, propone, advierte o denuncia, sin valorarlo, el tono hacia `[ACTOR]` es **NEU**, aunque el contenido de lo que dice sea favorable o desfavorable a algo o a alguien. Solo es POS o NEG si el título usa lenguaje valorativo sobre el actor (por ejemplo, "hace historia" es POS). La pregunta no es si la postura del actor es buena o mala, porque eso depende de la posición política de quien lee, sino si el título valora al actor.

## Columnas de la hoja

- `etiqueta`: POS, NEG o NEU.
- `dudoso`: escribir `x` si la decisión fue difícil.
- `comentario`: opcional, para anotar el motivo de una duda.

## Procedimiento

- Etiquetar sin consultar la clave (`etiquetado_clave.csv`) ni los resultados de los modelos.
- No hubo una segunda persona etiquetadora. Para estimar la consistencia del etiquetado se usan dos controles: (a) volver a etiquetar una submuestra de pares días después, sin ver las etiquetas originales (consistencia intra-codificador), y (b) evaluar los métodos automáticos en el conjunto argentino de Pérez, Alves Salgueiro et al. (2023), etiquetado por varias personas.

## Registro de cambios

- **Versión 2 (5 de diciembre de 2026).** Se agregó la regla 8. Durante el etiquetado de la muestra propia, los títulos que solo reportan declaraciones, propuestas o advertencias del actor recibieron etiquetas inconsistentes (NEU, POS o NEG según el contenido de la declaración). La regla se agregó antes de comparar las etiquetas con los modelos, y los pares marcados como dudosos se revisaron con ella.

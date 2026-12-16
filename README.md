# Redes de cobertura política en medios colombianos (elección presidencial de 2026)

**Autora:** Sara Nathalia Reina Torres
**Curso:** Análisis Estadístico de Redes, Departamento de Estadística, Universidad Nacional de Colombia, 2026-II
**Profesor:** Juan Camilo Sosa

Código y datos del proyecto final del curso. El proyecto estudia la cobertura que 28 medios colombianos dieron a 28 actores políticos entre el 3 de mayo y el 28 de junio de 2026. Tiene tres partes:

- **Atención:** qué medios cubren a cada actor más de lo esperado. Se usan una red bipartita medio–actor, dos proyecciones, detección de comunidades, un SBM bipartito de Poisson y un modelo de espacio latente.
- **Tono:** un índice de favorabilidad a partir del tono de cada título, clasificado con Claude Sonnet 5.5 y validado con etiquetas humanas.
- **Propiedad:** pruebas de permutación por grupo propietario.

El informe en PDF (`redes - proyecto - sara reina.pdf`) se entrega aparte.

## Estructura

```
redes - proyecto - sara reina.Rmd    documento principal: reproduce todos los resultados del informe
redes - proyecto - sara reina.html   el mismo documento compilado
redes-proyecto-sara-reina.Rproj      proyecto de RStudio (fija el directorio de trabajo)
R/                                   scripts de los pasos largos (tono, índice, SBM, espacio latente)
sql/                                 consultas a GDELT en Google BigQuery, numeradas en orden de ejecución
datos/                               datos de entrada y resultados guardados de los pasos largos
docs/libro_codigos_tono.md           libro de códigos usado para etiquetar el tono
```

## Cómo reproducir los resultados

1. Abra `redes-proyecto-sara-reina.Rproj` en RStudio.
2. Instale los paquetes:

   ```r
   install.packages(c("dplyr", "tidyr", "readr", "stringr", "stringi", "purrr", "tibble",
                      "knitr", "rmarkdown", "readxl", "writexl", "igraph", "network",
                      "ggplot2", "ggrepel", "blockmodels", "latentnet", "coda", "ellmer"))
   ```

3. Compile `redes - proyecto - sara reina.Rmd` con el botón *Knit*.

El documento lee los resultados guardados en `datos/`: la caché de tono, el bootstrap del índice, el SBM y el espacio latente. No llama a ninguna API y compila en pocos minutos. Todas las semillas están fijadas en el código.

### Volver a correr los pasos largos

`R/actualizar_todo.R` vuelve a calcular las capas de tono, el índice de favorabilidad, el SBM con bootstrap (unos 15 minutos) y el espacio latente (unos 8 minutos). Después compila el documento.

La clasificación del tono (`R/tono_clasificacion.R`) solo llama a la API de Anthropic si hay pares título–actor sin clasificar en `datos/tono/tono_cache.csv`. Con los datos entregados no queda ninguno, así que no se gastan créditos. Si hiciera falta clasificar pares nuevos, se necesita una clave propia en la variable de entorno `ANTHROPIC_API_KEY`, guardada en un archivo `.Renviron` que nunca se sube al repositorio.

La comparación con `pysentimiento`, en los scripts de validación, usa Python a través de `reticulate`. No es necesaria para compilar el documento principal.

## Datos

- **GDELT:** tabla `gdelt-bq.gdeltv2.gkg_partitioned`, consultada en BigQuery con las consultas de `sql/`. Los resultados están en `datos/catalogo_gdelt.csv` y en `datos/piloto/`.
- **Media Cloud:** exportaciones del buscador `search.mediacloud.org`, en `datos/mediacloud/`.
- **Clasificación de actores y propiedad de los medios:** `datos/actores_clasificacion.csv` y `datos/medios_propiedad.csv`, construidos por la autora.
- **Etiquetado manual del tono:** `datos/tono/etiquetado_manual*.xlsx`.
- **Resultados del clasificador:** `datos/tono/tono_cache.csv`, con una predicción por par título–actor y modelo.

Las respuestas en bruto de la Batch API (unos 85 MB) no se incluyen por su tamaño. Su contenido ya está en `tono_cache.csv`.

Los títulos de noticias pertenecen a sus medios. Se incluyen solo para reproducir el análisis académico.

## Uso de inteligencia artificial

- Claude Sonnet 5.5 y Claude Haiku 5.5 (Anthropic) se usaron como instrumento para clasificar el tono.
- Claude (Anthropic) se usó como asistente para el código, la metodología y la redacción.
- ChatGPT (OpenAI) se usó para la revisión metodológica y editorial.

Todas las sugerencias se verificaron contra el código y los datos.

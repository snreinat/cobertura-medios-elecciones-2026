-- Paso 3. ¿El título original está disponible y menciona a los actores que V2Persons pierde?
-- Semana de la primera vuelta, cinco medios grandes
-- Resultado guardado en datos/piloto/03_titulos_vs_personas.csv
WITH articulos AS (
  SELECT DISTINCT
    SourceCommonName AS medio,
    DocumentIdentifier AS url,
    REGEXP_EXTRACT(Extras, r'<PAGE_TITLE>(.*?)</PAGE_TITLE>') AS titulo,
    V2Persons
  FROM `gdelt-bq.gdeltv2.gkg_partitioned`
  WHERE _PARTITIONTIME BETWEEN TIMESTAMP('2026-05-24') AND TIMESTAMP('2026-05-31')
    AND V2Themes LIKE '%ELECTION%'
    AND SourceCommonName IN ('semana.com', 'eltiempo.com', 'elheraldo.co', 'lasillavacia.com', 'elcolombiano.com')
)
SELECT
  COUNT(*)                                              AS articulos,
  COUNTIF(titulo IS NOT NULL)                           AS con_titulo,
  COUNTIF(REGEXP_CONTAINS(LOWER(titulo), r'petro'))     AS titulo_petro,
  COUNTIF(REGEXP_CONTAINS(LOWER(V2Persons), r'petro'))  AS personas_petro,
  COUNTIF(REGEXP_CONTAINS(LOWER(titulo), r'cepeda'))    AS titulo_cepeda,
  COUNTIF(REGEXP_CONTAINS(LOWER(V2Persons), r'cepeda')) AS personas_cepeda,
  ARRAY_AGG(titulo IGNORE NULLS LIMIT 10)               AS titulos_ejemplo
FROM articulos

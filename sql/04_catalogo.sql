-- Paso 4. Catálogo de artículos electorales (un artículo por fila)
-- Resultado guardado en datos/catalogo_articulos.csv
SELECT
  SourceCommonName AS medio,
  DocumentIdentifier AS url,
  -- fecha de publicación según GDELT (AAAAMMDDhhmmss)
  MIN(PARSE_DATE('%Y%m%d', SUBSTR(CAST(DATE AS STRING), 1, 8))) AS fecha,
  ANY_VALUE(REGEXP_EXTRACT(Extras, r'<PAGE_TITLE>(.*?)</PAGE_TITLE>')) AS titulo
FROM `gdelt-bq.gdeltv2.gkg_partitioned`
WHERE _PARTITIONTIME BETWEEN TIMESTAMP('2026-05-03') AND TIMESTAMP('2026-06-28')
  AND V2Themes LIKE '%ELECTION%'
  AND (
    SourceCommonName IN (
      'semana.com', 'eltiempo.com', 'elheraldo.co', 'lafm.com.co', 'elpais.com.co',
      'pulzo.com', 'hoydiariodelmagdalena.com.co', 'lasillavacia.com', 'elcolombiano.com',
      'eluniversal.com.co', 'laopinion.co', 'elnuevosiglo.com.co', 'publimetro.co',
      'noticiasrcn.com', 'larepublica.co', 'portafolio.co', 'diariodelsur.com.co',
      'lanacion.com.co', 'elpilon.com.co', 'las2orillas.co', 'occidente.co',
      'elnuevodia.com.co', 'elinformador.com.co', 'elespectador.com', 'vanguardia.com'
    )
    -- Infobae solo en su sección Colombia
    OR (SourceCommonName = 'infobae.com' AND DocumentIdentifier LIKE '%infobae.com/colombia/%')
  )
GROUP BY medio, url
ORDER BY medio, fecha

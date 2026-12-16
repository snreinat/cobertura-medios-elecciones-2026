-- Paso 2. Personas más mencionadas según la columna V2Persons de GDELT
-- Resultado guardado en datos/piloto/02_personas_gdelt.csv
-- Conclusión: V2Persons no sirve para actores colombianos (traducción automática deforma nombres)
WITH articulos AS (
  SELECT DISTINCT
    SourceCommonName AS medio,
    DocumentIdentifier AS url,
    V2Persons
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
),
personas AS (
  SELECT
    medio,
    url,
    -- V2Persons viene como "Nombre,posicion;Nombre,posicion": se toma solo el nombre
    LOWER(TRIM(REGEXP_REPLACE(p, r',\d+$', ''))) AS persona
  FROM articulos,
  UNNEST(SPLIT(V2Persons, ';')) AS p
  WHERE p != ''
)
SELECT
  persona,
  COUNT(DISTINCT url)   AS articulos,
  COUNT(DISTINCT medio) AS medios
FROM personas
GROUP BY persona
ORDER BY articulos DESC
LIMIT 200

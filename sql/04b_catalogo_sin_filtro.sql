-- Paso 4b. Catálogo GDELT sin filtro ELECTION, prefiltrado por apellidos en el título
-- Reemplaza al paso 4: en el catálogo con filtro ELECTION se perdía cerca de la mitad
-- de los artículos cuyo título menciona a un actor.
-- Resultado: datos/catalogo_gdelt.csv
WITH articulos AS (
  SELECT
    SourceCommonName AS medio,
    DocumentIdentifier AS url,
    PARSE_DATE('%Y%m%d', SUBSTR(CAST(DATE AS STRING), 1, 8)) AS fecha,
    REGEXP_EXTRACT(Extras, r'<PAGE_TITLE>(.*?)</PAGE_TITLE>') AS titulo
  FROM `gdelt-bq.gdeltv2.gkg_partitioned`
  WHERE _PARTITIONTIME BETWEEN TIMESTAMP('2026-05-03') AND TIMESTAMP('2026-06-28')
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
)
SELECT
  medio,
  url,
  MIN(fecha) AS fecha,
  ANY_VALUE(titulo) AS titulo
FROM articulos
-- Prefiltro amplio por apellidos (el filtro exacto se aplica en R con el diccionario)
WHERE REGEXP_CONTAINS(LOWER(titulo),
  r'\b(petro|cepeda|espriella|abelardo|paloma|uribe|fajardo|vargas lleras|benedetti|oviedo|claudia l|penagos|quilcu|restrepo|eljach|ricardo roa|cabal|carrillo|arizabaleta|roy|botero|duque|gustavo bol|lara|caicedo|quintero|sarabia|lizcano|murillo|clara l|trump|rubio|bernie moreno|machado|milei|fujimori|tigre)')
GROUP BY medio, url
ORDER BY medio, fecha

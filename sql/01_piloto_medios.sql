-- Paso 1. Piloto: artículos por medio colombiano en la ventana electoral 2026
-- Ventana: 3 de mayo a 28 de junio de 2026 (primera vuelta 31 de mayo, segunda 21 de junio)
-- Resultado guardado en datos/piloto/01_piloto_medios.csv
SELECT
  SourceCommonName AS medio,
  COUNT(DISTINCT DocumentIdentifier) AS articulos_total,
  COUNT(DISTINCT IF(V2Themes LIKE '%ELECTION%', DocumentIdentifier, NULL)) AS articulos_electorales
FROM `gdelt-bq.gdeltv2.gkg_partitioned`
WHERE _PARTITIONTIME BETWEEN TIMESTAMP('2026-05-03') AND TIMESTAMP('2026-06-28')
  AND (
    SourceCommonName LIKE '%.co'
    OR SourceCommonName IN ('eltiempo.com', 'semana.com', 'elespectador.com',
                            'elcolombiano.com', 'elheraldo.co', 'elpais.com.co',
                            'pulzo.com', 'lasillavacia.com', 'caracol.com.co',
                            'bluradio.com', 'noticiasrcn.com')
  )
GROUP BY medio
ORDER BY articulos_electorales DESC
LIMIT 100

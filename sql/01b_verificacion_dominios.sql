-- Paso 1b. Verificación: ¿aparecen Caracol, Blu, El Espectador y otros medios con otro dominio?
-- Resultado guardado en datos/piloto/01b_verificacion_dominios.csv
SELECT
  SourceCommonName AS medio,
  COUNT(DISTINCT DocumentIdentifier) AS articulos_total,
  COUNT(DISTINCT IF(V2Themes LIKE '%ELECTION%', DocumentIdentifier, NULL)) AS articulos_electorales,
  ANY_VALUE(DocumentIdentifier) AS url_ejemplo
FROM `gdelt-bq.gdeltv2.gkg_partitioned`
WHERE _PARTITIONTIME BETWEEN TIMESTAMP('2026-05-03') AND TIMESTAMP('2026-06-28')
  AND (
       LOWER(SourceCommonName)   LIKE '%caracol%'
    OR LOWER(SourceCommonName)   LIKE '%blu%radio%'
    OR LOWER(SourceCommonName)   LIKE '%espectador%'
    OR LOWER(SourceCommonName)   LIKE '%rcn%'
    OR LOWER(SourceCommonName)   LIKE '%vanguardia%'
    OR LOWER(SourceCommonName)   LIKE '%cambio%'
    OR LOWER(SourceCommonName)   LIKE '%infobae%'
    OR LOWER(DocumentIdentifier) LIKE '%caracol.com.co%'
    OR LOWER(DocumentIdentifier) LIKE '%bluradio.com%'
  )
GROUP BY medio
ORDER BY articulos_electorales DESC
LIMIT 50

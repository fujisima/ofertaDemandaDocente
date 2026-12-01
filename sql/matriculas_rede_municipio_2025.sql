SELECT
  CAST(ANO AS INTEGER) AS ANO,
  NO_UF,
  CAST(CO_MUNICIPIO AS VARCHAR) AS COD_MUN,
  NO_MUNICIPIO,
  CASE ETAPA_ENSINO
    WHEN 'creche' THEN 'CRE'
    WHEN 'preescola' THEN 'PRE'
    WHEN 'anosiniciais' THEN 'AI'
    WHEN 'anosfinais' THEN 'AF'
    WHEN 'medio' THEN 'EM'
  END AS ETAPA_ENSINO,
  UPPER(TP_DEPENDENCIA_ADM) AS REDE_ENSINO,
  QT_MAT
FROM fujisima_db.view.tb_educacao_basica_matricula_rede
WHERE NIVEL = 'municipio'
  AND CAST(ANO AS INTEGER) = 2025
  AND ETAPA_ENSINO IN (
    'creche',
    'preescola',
    'anosiniciais',
    'anosfinais',
    'medio'
  )
  AND TP_DEPENDENCIA_ADM IN (
    'total',
    'federal',
    'estadual',
    'municipal',
    'privada'
  )
ORDER BY COD_MUN, ETAPA_ENSINO, REDE_ENSINO
;

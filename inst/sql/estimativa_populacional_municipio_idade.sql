SELECT
  COD_MUN,
  SIGLA,
  ANO,
  IDADE,
  POPULACAO
FROM fujisima_db.marts.tb_estimativa_populacional_municipio_idade
ORDER BY
  COD_MUN,
  ANO,
  IDADE
;

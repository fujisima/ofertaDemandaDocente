WITH populacao AS (
  SELECT *
  FROM fujisima_db.marts.tb_projecao_populacional_ibge
  WHERE
    SEXO = 'Ambos'
    AND LOCAL NOT IN (
      'Brasil',
      'Norte',
      'Nordeste',
      'Sudeste',
      'Sul',
      'Centro-Oeste'
    )
),

populacao_long AS (
  UNPIVOT populacao
  ON COLUMNS('^[0-9]{4}$')
  INTO
    NAME ANO
    VALUE POPULACAO
)

SELECT
  SIGLA,
  LOCAL,
  CAST(ANO AS INTEGER) AS ANO,
  CAST(IDADE AS INTEGER) AS IDADE,
  POPULACAO
FROM populacao_long
ORDER BY
  SIGLA,
  ANO,
  IDADE
;

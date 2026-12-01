-- Projecao municipal controlada pela projecao da UF.
-- A participacao de cada municipio na UF e fixada, por idade simples, em 2025.

CREATE OR REPLACE TABLE
  fujisima_db.marts.tb_projecao_populacional_municipio_idade
AS
WITH base_municipal AS (
  SELECT
    COD_MUN,
    SIGLA,
    IDADE,
    POPULACAO
  FROM fujisima_db.marts.tb_estimativa_populacional_municipio_idade
  WHERE
    ANO = 2025
    AND IDADE BETWEEN 0 AND 19
),

nomes_municipios AS (
  SELECT
    CO_MUNICIPIO AS COD_MUN,
    ANY_VALUE(NO_MUNICIPIO) AS NO_MUNICIPIO
  FROM fujisima_db.marts.tb_educacao_basica_municipio_matricula
  WHERE TRY_CAST(ANO AS INTEGER) = 2025
  GROUP BY CO_MUNICIPIO
),

totais_uf_base AS (
  SELECT
    SIGLA,
    IDADE,
    SUM(POPULACAO) AS POPULACAO_UF_BASE
  FROM base_municipal
  GROUP BY SIGLA, IDADE
),

participacoes AS (
  SELECT
    b.COD_MUN,
    n.NO_MUNICIPIO,
    b.SIGLA,
    b.IDADE,
    b.POPULACAO / t.POPULACAO_UF_BASE AS PARTICIPACAO_UF
  FROM base_municipal AS b
  INNER JOIN totais_uf_base AS t
    USING (SIGLA, IDADE)
  LEFT JOIN nomes_municipios AS n
    USING (COD_MUN)
),

projecao_uf AS (
  SELECT *
  FROM fujisima_db.marts.tb_projecao_populacional_ibge
  WHERE
    SEXO = 'Ambos'
    AND IDADE BETWEEN 0 AND 19
    AND LOCAL NOT IN (
      'Brasil',
      'Norte',
      'Nordeste',
      'Sudeste',
      'Sul',
      'Centro-Oeste'
    )
),

projecao_uf_long AS (
  UNPIVOT projecao_uf
  ON COLUMNS('^[0-9]{4}$')
  INTO
    NAME ANO
    VALUE POPULACAO_UF
)

SELECT
  p.COD_MUN,
  p.NO_MUNICIPIO,
  p.SIGLA,
  CAST(u.ANO AS INTEGER) AS ANO,
  p.IDADE,
  p.PARTICIPACAO_UF * u.POPULACAO_UF AS POPULACAO,
  p.PARTICIPACAO_UF,
  2025 AS ANO_BASE,
  'participacao_fixa_uf_idade_2025' AS METODO,
  CASE
    WHEN CAST(u.ANO AS INTEGER) = 2025 THEN 'estimativa'
    ELSE 'projecao_controlada'
  END AS TIPO_DADO
FROM participacoes AS p
INNER JOIN projecao_uf_long AS u
  USING (SIGLA, IDADE)
WHERE CAST(u.ANO AS INTEGER) BETWEEN 2025 AND 2070
;

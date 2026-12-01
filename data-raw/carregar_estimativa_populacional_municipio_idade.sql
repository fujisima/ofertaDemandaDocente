-- Executar no MotherDuck somente depois de configurar um secret S3 com
-- permissao de leitura para s3://fujisima/ripsa/.
--
-- A fonte contem estimativas de 2000 a 2025 e idades simples de 0 a 80.
-- Nao estender esta tabela para anos posteriores a 2025: a projecao por UF
-- ate 2070 e outro produto, com cobertura e metodologia diferentes.

CREATE OR REPLACE TABLE
  fujisima_db.marts.tb_estimativa_populacional_municipio_idade
AS
SELECT
  LPAD(CAST(cod_mun AS VARCHAR), 7, '0') AS COD_MUN,
  CASE SUBSTRING(LPAD(CAST(cod_mun AS VARCHAR), 7, '0'), 1, 2)
    WHEN '11' THEN 'RO'
    WHEN '12' THEN 'AC'
    WHEN '13' THEN 'AM'
    WHEN '14' THEN 'RR'
    WHEN '15' THEN 'PA'
    WHEN '16' THEN 'AP'
    WHEN '17' THEN 'TO'
    WHEN '21' THEN 'MA'
    WHEN '22' THEN 'PI'
    WHEN '23' THEN 'CE'
    WHEN '24' THEN 'RN'
    WHEN '25' THEN 'PB'
    WHEN '26' THEN 'PE'
    WHEN '27' THEN 'AL'
    WHEN '28' THEN 'SE'
    WHEN '29' THEN 'BA'
    WHEN '31' THEN 'MG'
    WHEN '32' THEN 'ES'
    WHEN '33' THEN 'RJ'
    WHEN '35' THEN 'SP'
    WHEN '41' THEN 'PR'
    WHEN '42' THEN 'SC'
    WHEN '43' THEN 'RS'
    WHEN '50' THEN 'MS'
    WHEN '51' THEN 'MT'
    WHEN '52' THEN 'GO'
    WHEN '53' THEN 'DF'
  END AS SIGLA,
  CAST(ano AS INTEGER) AS ANO,
  CAST(idade AS INTEGER) AS IDADE,
  CAST(populacao AS DOUBLE) AS POPULACAO
FROM read_parquet(
  's3://fujisima/ripsa/populacao_municipio_idade_2000_2025.parquet'
)
;

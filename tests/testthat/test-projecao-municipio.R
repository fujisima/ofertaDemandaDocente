test_that("projetar_populacao_municipal preserva a base e controla pela UF", {
  populacao_municipal <- data.frame(
    COD_MUN = rep(c("1100015", "1100023"), each = 2),
    NO_MUNICIPIO = rep(c("Municipio A", "Municipio B"), each = 2),
    SIGLA = "RO",
    ANO = 2025,
    IDADE = rep(0:1, times = 2),
    POPULACAO = c(40, 30, 60, 70),
    stringsAsFactors = FALSE
  )
  projecao_uf <- data.frame(
    SIGLA = "RO",
    ANO = rep(c(2025, 2026), each = 2),
    IDADE = rep(0:1, times = 2),
    POPULACAO = c(100, 100, 110, 120),
    stringsAsFactors = FALSE
  )

  resultado <- projetar_populacao_municipal(
    populacao_municipal = populacao_municipal,
    projecao_uf = projecao_uf,
    anos = 2025:2026,
    idades = 0:1
  )

  base <- resultado[resultado$ANO == 2025, ]
  expect_equal(base$POPULACAO, populacao_municipal$POPULACAO)

  totais <- aggregate(
    POPULACAO ~ SIGLA + ANO + IDADE,
    data = resultado,
    FUN = sum
  )
  totais <- totais[order(totais$ANO, totais$IDADE), ]
  expect_equal(totais$POPULACAO, projecao_uf$POPULACAO)
  expect_equal(
    resultado$TIPO_DADO,
    rep(c("estimativa", "projecao_controlada"), each = 2, times = 2)
  )
})

test_that("projetar_populacao_municipal exige fechamento no ano-base", {
  populacao_municipal <- data.frame(
    COD_MUN = "1100015",
    SIGLA = "RO",
    ANO = 2025,
    IDADE = 0,
    POPULACAO = 90
  )
  projecao_uf <- data.frame(
    SIGLA = "RO",
    ANO = 2025,
    IDADE = 0,
    POPULACAO = 100
  )

  expect_error(
    projetar_populacao_municipal(
      populacao_municipal,
      projecao_uf,
      anos = 2025,
      idades = 0
    ),
    "A soma municipal nao coincide com a populacao da UF no ano-base",
    fixed = TRUE
  )
})

test_that("agregar_populacao_municipal_etapa usa as faixas escolares", {
  populacao <- data.frame(
    COD_MUN = "1100015",
    SIGLA = "RO",
    ANO = 2026,
    IDADE = 0:19,
    POPULACAO = 1,
    stringsAsFactors = FALSE
  )

  resultado <- agregar_populacao_municipal_etapa(populacao)

  expect_equal(
    resultado$ETAPA_ENSINO,
    c("AF", "AI", "CRE", "EM", "POS_EM", "PRE")
  )
  expect_equal(resultado$POPULACAO, c(4, 5, 4, 3, 2, 2))
})

test_that("controlar_projecao_matriculas_municipio fecha nos totais da UF", {
  municipais <- data.frame(
    ANO = 2026,
    SIGLA_UF = "RO",
    COD_MUN = c("1100015", "1100023"),
    NO_MUNICIPIO = c("Municipio A", "Municipio B"),
    ETAPA_ENSINO = "CRE",
    ETAPA_ENSINO_NOME = "Creche",
    TOTAL_MATRICULAS = c(40, 60),
    stringsAsFactors = FALSE
  )
  uf <- data.frame(
    ANO = 2026,
    SIGLA_UF = "RO",
    NO_UF = "Rondonia",
    ETAPA_ENSINO = "CRE",
    ETAPA_ENSINO_NOME = "Creche",
    TOTAL_MATRICULAS = 120,
    stringsAsFactors = FALSE
  )

  resultado <- controlar_projecao_matriculas_municipio(municipais, uf)

  expect_equal(resultado$MATRICULAS_PRELIMINARES, c(40, 60))
  expect_equal(resultado$TOTAL_PRELIMINAR_UF, c(100, 100))
  expect_equal(resultado$TOTAL_CONTROLE_UF, c(120, 120))
  expect_equal(resultado$FATOR_AJUSTE_UF, c(1.2, 1.2))
  expect_equal(resultado$DESVIO_RELATIVO_UF, c(0.2, 0.2))
  expect_equal(resultado$TOTAL_MATRICULAS, c(48, 72))
  expect_equal(sum(resultado$TOTAL_MATRICULAS), uf$TOTAL_MATRICULAS)
})

test_that("projecao municipal resolve uma meta por UF sem duplicar municipios", {
  indicadores <- data.frame(
    ANO = 2025,
    SIGLA_UF = "RO",
    COD_MUN = c("1100015", "1100023"),
    NO_MUNICIPIO = c("Municipio A", "Municipio B"),
    FAIXA_ETARIA = "0 a 3 anos",
    ETAPA_ENSINO = "CRE",
    ETAPA_ENSINO_NOME = "Creche",
    RZ_AVANCADOS = 0.5,
    RZ_DEF_1 = 0.3,
    RZ_DEF_2 = 0.2,
    TAXA_BRUTA_MATRICULA = c(60, 70),
    TAXA_LIQUIDA_MATRICULA = c(50, 60),
    stringsAsFactors = FALSE
  )
  populacao <- data.frame(
    COD_MUN = c("1100015", "1100023"),
    SIGLA = "RO",
    ETAPA_ENSINO = "CRE",
    ANO = 2026,
    POPULACAO = c(100, 200),
    stringsAsFactors = FALSE
  )
  metas <- criar_metas_indicadores_gerais(
    taxa_bruta_matricula = c("0 a 3 anos" = 90),
    taxa_liquida_matricula = c("0 a 3 anos" = 80),
    ano_target = 2036
  )

  resultado <- projetar_indicadores_matricula_municipio(
    indicadores_observados = indicadores,
    populacao = populacao,
    metas = metas,
    anos = 2026
  )

  expect_equal(nrow(resultado), 2)
  expect_setequal(resultado$COD_MUN, c("1100015", "1100023"))
})

test_that("percentual de EPT converge para a meta ou avanca acima dela", {
  observados <- data.frame(
    ANO = 2025,
    NO_UF = c("Acre", "Alagoas", "Piauí"),
    GRUPO_LOCALIZACAO = "Interior",
    P_EM_PROPEDEUTICO = c(0.7, 0.5, 0.35),
    P_EM_EPT = c(0.3, 0.5, 0.65)
  )
  metas <- criar_metas_percentual_ept(
    percentual_ept = 50,
    incremento_acima_meta = 10,
    ano_target = 2036
  )

  resultado <- projetar_percentuais_ept(
    percentuais_observados = observados,
    metas = metas,
    anos = c(2026, 2036),
    ano_base = 2025
  )
  resultado_2036 <- resultado[resultado$ANO == 2036, ]

  expect_equal(resultado_2036$P_EM_EPT, c(0.5, 0.6, 0.75))
  expect_equal(
    resultado_2036$P_EM_PROPEDEUTICO + resultado_2036$P_EM_EPT,
    c(1, 1, 1)
  )
  expect_equal(
    resultado$P_EM_EPT[
      resultado$ANO == 2026 & resultado$NO_UF == "Acre"
    ],
    0.3 + (0.5 - 0.3) / 11
  )
})

test_that("composicao projetada do ensino medio varia por ano", {
  matriculas <- data.frame(
    ANO = c(2026, 2036),
    UF = 12,
    SIGLA_UF = "AC",
    NO_UF = "Acre",
    criterio_localizacao = "Capital",
    grupo_localizacao = "Interior",
    ETAPA_ENSINO = "EM",
    ETAPA_ENSINO_NOME = "Ensino medio",
    TOTAL_MATRICULAS = 100
  )
  observados <- data.frame(
    ANO = 2025,
    NO_UF = "Acre",
    GRUPO_LOCALIZACAO = "Interior",
    P_EM_PROPEDEUTICO = 0.7,
    P_EM_EPT = 0.3
  )
  projetados <- data.frame(
    ANO = c(2026, 2036),
    NO_UF = "Acre",
    GRUPO_LOCALIZACAO = "Interior",
    P_EM_PROPEDEUTICO = c(0.68, 0.5),
    P_EM_EPT = c(0.32, 0.5)
  )

  resultado <- detalhar_ensino_medio_localizacao(
    matriculas_etapa = matriculas,
    percentuais_em_localizacao = observados,
    percentuais_em_projetados = projetados,
    ano_referencia_composicao = 2025
  )

  expect_equal(resultado$P_COMPOSICAO, c(0.68, 0.32, 0.5, 0.5))
  expect_equal(
    aggregate(TOTAL_MATRICULAS ~ ANO, resultado, sum)$TOTAL_MATRICULAS,
    c(100, 100)
  )
})

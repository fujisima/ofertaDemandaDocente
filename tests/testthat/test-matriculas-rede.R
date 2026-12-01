criar_matriculas_rede_teste <- function() {
  redes <- c("TOTAL", "FEDERAL", "ESTADUAL", "MUNICIPAL", "PRIVADA")
  data.frame(
    ANO = 2025,
    SIGLA_UF = rep(c("RO", "RO", "AC"), each = length(redes)),
    COD_MUN = rep(c("1100015", "1100023", "1200013"), each = length(redes)),
    NO_MUNICIPIO = rep(c("Municipio A", "Municipio B", "Municipio C"), each = length(redes)),
    ETAPA_ENSINO = "CRE",
    REDE_ENSINO = rep(redes, times = 3),
    QT_MAT = c(
      100, 10, 20, 30, 40,
      0, 0, 0, 0, 0,
      0, 0, 0, 0, 0
    ),
    stringsAsFactors = FALSE
  )
}

test_that("calcular_participacoes_rede_municipio usa 2025 e aplica fallbacks", {
  resultado <- calcular_participacoes_rede_municipio(
    criar_matriculas_rede_teste(),
    ano_referencia = 2025
  )

  municipio_a <- resultado[resultado$COD_MUN == "1100015", ]
  municipio_b <- resultado[resultado$COD_MUN == "1100023", ]
  municipio_c <- resultado[resultado$COD_MUN == "1200013", ]

  expect_equal(municipio_a$PARTICIPACAO_REDE, c(0.1, 0.2, 0.3, 0.4))
  expect_equal(municipio_b$PARTICIPACAO_REDE, c(0.1, 0.2, 0.3, 0.4))
  expect_equal(municipio_c$PARTICIPACAO_REDE, c(0.1, 0.2, 0.3, 0.4))
  expect_true(all(municipio_a$FONTE_PARTICIPACAO == "municipio"))
  expect_true(all(municipio_b$FONTE_PARTICIPACAO == "uf"))
  expect_true(all(municipio_c$FONTE_PARTICIPACAO == "brasil"))
  expect_false(any(municipio_a$USOU_FALLBACK))
  expect_true(all(municipio_b$USOU_FALLBACK))
  expect_true(all(municipio_c$USOU_FALLBACK))
})

test_that("calcular_participacoes_rede_municipio exige fechamento das redes", {
  dados <- criar_matriculas_rede_teste()
  dados$QT_MAT[dados$COD_MUN == "1100015" & dados$REDE_ENSINO == "PRIVADA"] <- 39

  expect_error(
    calcular_participacoes_rede_municipio(dados),
    "A soma das redes nao coincide com o total municipal da etapa",
    fixed = TRUE
  )
})

test_that("distribuir_matriculas_municipio_rede preserva o total municipal", {
  participacoes <- calcular_participacoes_rede_municipio(
    criar_matriculas_rede_teste()
  )
  projecoes <- data.frame(
    ANO = c(2026, 2026, 2026),
    SIGLA_UF = c("RO", "RO", "RO"),
    COD_MUN = c("1100015", "1100023", "1100015"),
    NO_MUNICIPIO = c("Municipio A", "Municipio B", "Municipio A"),
    ETAPA_ENSINO = c("CRE", "CRE", "POS_EM"),
    TOTAL_MATRICULAS = c(200, 50, 25),
    stringsAsFactors = FALSE
  )

  resultado <- distribuir_matriculas_municipio_rede(
    matriculas_municipio = projecoes,
    participacoes_rede = participacoes
  )

  expect_equal(nrow(resultado), 8)
  expect_false("POS_EM" %in% resultado$ETAPA_ENSINO)
  expect_equal(
    resultado$TOTAL_MATRICULAS[resultado$COD_MUN == "1100015"],
    c(20, 40, 60, 80)
  )
  expect_equal(
    resultado$TOTAL_MATRICULAS[resultado$COD_MUN == "1100023"],
    c(5, 10, 15, 20)
  )
  expect_equal(
    aggregate(
      TOTAL_MATRICULAS ~ COD_MUN,
      data = resultado,
      FUN = sum
    )$TOTAL_MATRICULAS,
    c(200, 50)
  )
  expect_true(all(resultado$ANO_REFERENCIA == 2025))
  expect_true(all(resultado$TIPO_DADO_REDE == "projetado_participacao_fixa"))
})

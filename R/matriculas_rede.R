#' Ler matriculas municipais por rede de ensino em 2025
#'
#' Le as matriculas municipais de creche, pre-escola, anos iniciais, anos
#' finais e ensino medio, desagregadas entre as redes federal, estadual,
#' municipal e privada. As linhas de total sao preservadas para validar o
#' fechamento das redes.
#'
#' @param fonte Fonte dos dados. Use `"pacote"` para ler o snapshot Parquet
#'   instalado com o pacote ou `"motherduck"` para consultar o MotherDuck.
#' @param con Conexao opcional com MotherDuck. Usada apenas quando
#'   `fonte = "motherduck"`. Se omitida, uma nova conexao sera aberta e fechada
#'   automaticamente. Se informada sem `fonte`, a fonte MotherDuck sera usada.
#'
#' @return Data frame com matriculas municipais por etapa e rede em 2025.
#' @export
ler_matriculas_rede_municipio_2025 <- function(
  fonte = c("pacote", "motherduck"),
  con = NULL
) {
  if (!missing(fonte) && missing(con) && inherits(fonte, "DBIConnection")) {
    con <- fonte
    fonte <- "motherduck"
  }

  if (!missing(con) && missing(fonte)) {
    fonte <- "motherduck"
  }

  fonte <- match.arg(fonte)

  if (identical(fonte, "pacote")) {
    return(read_package_parquet("matriculas_rede_municipio_2025.parquet"))
  }

  if (is.null(con)) {
    con <- motherduck_connect()
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  }

  resultado <- motherduck_read_sql(
    sql_path("matriculas_rede_municipio_2025.sql"),
    con = con
  )
  resultado$SIGLA_UF <- sigla_uf_ibge(
    suppressWarnings(as.integer(substr(resultado$COD_MUN, 1, 2)))
  )

  if (anyNA(resultado$SIGLA_UF)) {
    stop("Ha municipios com codigo de UF desconhecido.", call. = FALSE)
  }

  resultado[, c(
    "ANO", "SIGLA_UF", "NO_UF", "COD_MUN", "NO_MUNICIPIO",
    "ETAPA_ENSINO", "REDE_ENSINO", "QT_MAT"
  )]
}

#' Calcular participacoes municipais por rede de ensino
#'
#' Calcula a participacao de cada rede nas matriculas do municipio e etapa no
#' ano de referencia. Quando o municipio nao possui matriculas na etapa, usa a
#' participacao da UF e, se ela tambem nao estiver disponivel, a participacao
#' nacional.
#'
#' @param matriculas_rede Matriculas municipais por etapa e rede, incluindo
#'   uma linha `TOTAL` para cada municipio e etapa.
#' @param ano_referencia Ano usado para calcular as participacoes.
#'
#' @return Data frame com uma participacao para cada municipio, etapa e rede,
#'   alem dos campos de auditoria do fallback.
#' @export
calcular_participacoes_rede_municipio <- function(
  matriculas_rede,
  ano_referencia = 2025
) {
  colunas <- c(
    "ANO", "SIGLA_UF", "COD_MUN", "NO_MUNICIPIO", "ETAPA_ENSINO",
    "REDE_ENSINO", "QT_MAT"
  )
  validar_colunas(matriculas_rede, colunas, "matriculas_rede")

  etapas <- c("CRE", "PRE", "AI", "AF", "EM")
  redes <- c("FEDERAL", "ESTADUAL", "MUNICIPAL", "PRIVADA")
  dados <- matriculas_rede[
    matriculas_rede$ANO == ano_referencia &
      matriculas_rede$ETAPA_ENSINO %in% etapas &
      matriculas_rede$REDE_ENSINO %in% c(redes, "TOTAL"),
    colunas
  ]

  if (nrow(dados) == 0) {
    stop("Nao ha matriculas por rede no ano de referencia.", call. = FALSE)
  }
  if (anyNA(dados) || any(dados$QT_MAT < 0)) {
    stop("As matriculas por rede devem ser nao negativas e sem NA.", call. = FALSE)
  }

  chaves <- c("ANO", "COD_MUN", "ETAPA_ENSINO", "REDE_ENSINO")
  if (anyDuplicated(dados[chaves])) {
    stop("Ha chaves duplicadas de municipio, etapa e rede.", call. = FALSE)
  }

  identificacao <- unique(dados[, c(
    "SIGLA_UF", "COD_MUN", "NO_MUNICIPIO", "ETAPA_ENSINO"
  )])
  if (anyDuplicated(identificacao[, c("COD_MUN", "ETAPA_ENSINO")])) {
    stop("Ha identificacoes municipais inconsistentes.", call. = FALSE)
  }

  totais <- dados[dados$REDE_ENSINO == "TOTAL", c(
    "SIGLA_UF", "COD_MUN", "ETAPA_ENSINO", "QT_MAT"
  )]
  names(totais)[names(totais) == "QT_MAT"] <- "QT_MAT_TOTAL_REFERENCIA"

  rede <- dados[dados$REDE_ENSINO %in% redes, ]
  contagem_redes <- aggregate(
    rede$REDE_ENSINO,
    by = rede[c("COD_MUN", "ETAPA_ENSINO")],
    FUN = function(x) length(unique(x))
  )
  if (any(contagem_redes$x != length(redes))) {
    stop("Cada municipio e etapa deve conter as quatro redes de ensino.", call. = FALSE)
  }

  soma_redes <- aggregate(
    rede$QT_MAT,
    by = rede[c("SIGLA_UF", "COD_MUN", "ETAPA_ENSINO")],
    FUN = sum
  )
  names(soma_redes)[names(soma_redes) == "x"] <- "SOMA_REDES"
  fechamento <- merge(
    totais,
    soma_redes,
    by = c("SIGLA_UF", "COD_MUN", "ETAPA_ENSINO"),
    all = TRUE
  )
  if (anyNA(fechamento) ||
      any(abs(fechamento$QT_MAT_TOTAL_REFERENCIA - fechamento$SOMA_REDES) > 1e-9)) {
    stop("A soma das redes nao coincide com o total municipal da etapa.", call. = FALSE)
  }

  rede <- merge(
    rede,
    totais,
    by = c("SIGLA_UF", "COD_MUN", "ETAPA_ENSINO"),
    all.x = TRUE
  )

  totais_uf <- aggregate(
    QT_MAT ~ SIGLA_UF + ETAPA_ENSINO + REDE_ENSINO,
    data = rede,
    FUN = sum
  )
  denominadores_uf <- aggregate(
    QT_MAT_TOTAL_REFERENCIA ~ SIGLA_UF + ETAPA_ENSINO,
    data = totais,
    FUN = sum
  )
  totais_uf <- merge(
    totais_uf,
    denominadores_uf,
    by = c("SIGLA_UF", "ETAPA_ENSINO"),
    all.x = TRUE
  )
  totais_uf$PARTICIPACAO_UF <- with(
    totais_uf,
    ifelse(QT_MAT_TOTAL_REFERENCIA > 0, QT_MAT / QT_MAT_TOTAL_REFERENCIA, NA_real_)
  )

  totais_brasil <- aggregate(
    QT_MAT ~ ETAPA_ENSINO + REDE_ENSINO,
    data = rede,
    FUN = sum
  )
  denominadores_brasil <- aggregate(
    QT_MAT_TOTAL_REFERENCIA ~ ETAPA_ENSINO,
    data = totais,
    FUN = sum
  )
  totais_brasil <- merge(
    totais_brasil,
    denominadores_brasil,
    by = "ETAPA_ENSINO",
    all.x = TRUE
  )
  totais_brasil$PARTICIPACAO_BRASIL <- with(
    totais_brasil,
    ifelse(QT_MAT_TOTAL_REFERENCIA > 0, QT_MAT / QT_MAT_TOTAL_REFERENCIA, NA_real_)
  )

  rede <- merge(
    rede,
    totais_uf[, c("SIGLA_UF", "ETAPA_ENSINO", "REDE_ENSINO", "PARTICIPACAO_UF")],
    by = c("SIGLA_UF", "ETAPA_ENSINO", "REDE_ENSINO"),
    all.x = TRUE
  )
  rede <- merge(
    rede,
    totais_brasil[, c("ETAPA_ENSINO", "REDE_ENSINO", "PARTICIPACAO_BRASIL")],
    by = c("ETAPA_ENSINO", "REDE_ENSINO"),
    all.x = TRUE
  )

  tem_municipio <- rede$QT_MAT_TOTAL_REFERENCIA > 0
  tem_uf <- !is.na(rede$PARTICIPACAO_UF)
  rede$PARTICIPACAO_REDE <- ifelse(
    tem_municipio,
    rede$QT_MAT / rede$QT_MAT_TOTAL_REFERENCIA,
    ifelse(tem_uf, rede$PARTICIPACAO_UF, rede$PARTICIPACAO_BRASIL)
  )
  rede$FONTE_PARTICIPACAO <- ifelse(
    tem_municipio,
    "municipio",
    ifelse(tem_uf, "uf", "brasil")
  )
  rede$USOU_FALLBACK <- !tem_municipio
  rede$ANO_REFERENCIA <- as.integer(ano_referencia)
  rede$METODO_PARTICIPACAO <- "participacao_ultimo_ano_disponivel"

  if (anyNA(rede$PARTICIPACAO_REDE)) {
    stop("Nao foi possivel calcular a participacao de todas as redes.", call. = FALSE)
  }

  soma_participacoes <- aggregate(
    rede$PARTICIPACAO_REDE,
    by = rede[c("COD_MUN", "ETAPA_ENSINO")],
    FUN = sum
  )
  if (any(abs(soma_participacoes$x - 1) > 1e-9)) {
    stop("As participacoes das redes nao somam um.", call. = FALSE)
  }

  resultado <- rede[, c(
    "ANO_REFERENCIA", "SIGLA_UF", "COD_MUN", "NO_MUNICIPIO",
    "ETAPA_ENSINO", "REDE_ENSINO", "QT_MAT",
    "QT_MAT_TOTAL_REFERENCIA", "PARTICIPACAO_REDE",
    "METODO_PARTICIPACAO", "FONTE_PARTICIPACAO", "USOU_FALLBACK"
  )]
  names(resultado)[names(resultado) == "QT_MAT"] <- "QT_MAT_REDE_REFERENCIA"
  resultado <- resultado[order(
    resultado$SIGLA_UF,
    resultado$COD_MUN,
    match(resultado$ETAPA_ENSINO, etapas),
    match(resultado$REDE_ENSINO, redes)
  ), ]
  row.names(resultado) <- NULL
  resultado
}

#' Calcular participacoes por rede de ensino na UF
#'
#' Calcula a participacao de cada rede nas matriculas da UF e etapa no ano de
#' referencia. As matriculas municipais sao agregadas por UF antes do calculo.
#' Quando a UF nao possui matriculas na etapa, usa a participacao nacional.
#'
#' @param matriculas_rede Matriculas por etapa e rede, incluindo uma linha
#'   `TOTAL` para cada municipio e etapa, como retornado por
#'   [ler_matriculas_rede_municipio_2025()].
#' @param ano_referencia Ano usado para calcular as participacoes.
#'
#' @return Data frame com uma participacao para cada UF, etapa e rede, alem dos
#'   campos de auditoria do fallback.
#' @export
calcular_participacoes_rede_uf <- function(
  matriculas_rede,
  ano_referencia = 2025
) {
  colunas <- c(
    "ANO", "SIGLA_UF", "NO_UF", "ETAPA_ENSINO", "REDE_ENSINO", "QT_MAT"
  )
  validar_colunas(matriculas_rede, colunas, "matriculas_rede")

  etapas <- c("CRE", "PRE", "AI", "AF", "EM")
  redes <- c("FEDERAL", "ESTADUAL", "MUNICIPAL", "PRIVADA")
  dados <- matriculas_rede[
    matriculas_rede$ANO == ano_referencia &
      matriculas_rede$ETAPA_ENSINO %in% etapas &
      matriculas_rede$REDE_ENSINO %in% c(redes, "TOTAL"),
    colunas
  ]

  if (nrow(dados) == 0) {
    stop("Nao ha matriculas por rede no ano de referencia.", call. = FALSE)
  }
  if (anyNA(dados) || any(dados$QT_MAT < 0)) {
    stop("As matriculas por rede devem ser nao negativas e sem NA.", call. = FALSE)
  }

  identificacao <- unique(dados[, c("SIGLA_UF", "NO_UF")])
  if (anyDuplicated(identificacao$SIGLA_UF)) {
    stop("Ha identificacoes de UF inconsistentes.", call. = FALSE)
  }

  dados_uf <- aggregate(
    QT_MAT ~ ANO + SIGLA_UF + NO_UF + ETAPA_ENSINO + REDE_ENSINO,
    data = dados,
    FUN = sum
  )

  totais <- dados_uf[dados_uf$REDE_ENSINO == "TOTAL", c(
    "SIGLA_UF", "NO_UF", "ETAPA_ENSINO", "QT_MAT"
  )]
  names(totais)[names(totais) == "QT_MAT"] <- "QT_MAT_TOTAL_REFERENCIA"

  rede <- dados_uf[dados_uf$REDE_ENSINO %in% redes, ]
  contagem_redes <- aggregate(
    rede$REDE_ENSINO,
    by = rede[c("SIGLA_UF", "ETAPA_ENSINO")],
    FUN = function(x) length(unique(x))
  )
  if (any(contagem_redes$x != length(redes))) {
    stop("Cada UF e etapa deve conter as quatro redes de ensino.", call. = FALSE)
  }

  soma_redes <- aggregate(
    rede$QT_MAT,
    by = rede[c("SIGLA_UF", "NO_UF", "ETAPA_ENSINO")],
    FUN = sum
  )
  names(soma_redes)[names(soma_redes) == "x"] <- "SOMA_REDES"
  fechamento <- merge(
    totais,
    soma_redes,
    by = c("SIGLA_UF", "NO_UF", "ETAPA_ENSINO"),
    all = TRUE
  )
  if (anyNA(fechamento) ||
      any(abs(fechamento$QT_MAT_TOTAL_REFERENCIA - fechamento$SOMA_REDES) > 1e-9)) {
    stop("A soma das redes nao coincide com o total da UF na etapa.", call. = FALSE)
  }

  rede <- merge(
    rede,
    totais,
    by = c("SIGLA_UF", "NO_UF", "ETAPA_ENSINO"),
    all.x = TRUE
  )

  totais_brasil <- aggregate(
    QT_MAT ~ ETAPA_ENSINO + REDE_ENSINO,
    data = rede,
    FUN = sum
  )
  denominadores_brasil <- aggregate(
    QT_MAT_TOTAL_REFERENCIA ~ ETAPA_ENSINO,
    data = totais,
    FUN = sum
  )
  totais_brasil <- merge(
    totais_brasil,
    denominadores_brasil,
    by = "ETAPA_ENSINO",
    all.x = TRUE
  )
  totais_brasil$PARTICIPACAO_BRASIL <- with(
    totais_brasil,
    ifelse(QT_MAT_TOTAL_REFERENCIA > 0, QT_MAT / QT_MAT_TOTAL_REFERENCIA, NA_real_)
  )

  rede <- merge(
    rede,
    totais_brasil[, c("ETAPA_ENSINO", "REDE_ENSINO", "PARTICIPACAO_BRASIL")],
    by = c("ETAPA_ENSINO", "REDE_ENSINO"),
    all.x = TRUE
  )

  tem_uf <- rede$QT_MAT_TOTAL_REFERENCIA > 0
  rede$PARTICIPACAO_REDE <- ifelse(
    tem_uf,
    rede$QT_MAT / rede$QT_MAT_TOTAL_REFERENCIA,
    rede$PARTICIPACAO_BRASIL
  )
  rede$FONTE_PARTICIPACAO <- ifelse(tem_uf, "uf", "brasil")
  rede$USOU_FALLBACK <- !tem_uf
  rede$ANO_REFERENCIA <- as.integer(ano_referencia)
  rede$METODO_PARTICIPACAO <- "participacao_ultimo_ano_disponivel"

  if (anyNA(rede$PARTICIPACAO_REDE)) {
    stop("Nao foi possivel calcular a participacao de todas as redes.", call. = FALSE)
  }

  soma_participacoes <- aggregate(
    rede$PARTICIPACAO_REDE,
    by = rede[c("SIGLA_UF", "ETAPA_ENSINO")],
    FUN = sum
  )
  if (any(abs(soma_participacoes$x - 1) > 1e-9)) {
    stop("As participacoes das redes nao somam um.", call. = FALSE)
  }

  resultado <- rede[, c(
    "ANO_REFERENCIA", "SIGLA_UF", "NO_UF", "ETAPA_ENSINO",
    "REDE_ENSINO", "QT_MAT", "QT_MAT_TOTAL_REFERENCIA",
    "PARTICIPACAO_REDE", "METODO_PARTICIPACAO",
    "FONTE_PARTICIPACAO", "USOU_FALLBACK"
  )]
  names(resultado)[names(resultado) == "QT_MAT"] <- "QT_MAT_REDE_REFERENCIA"
  resultado <- resultado[order(
    resultado$SIGLA_UF,
    match(resultado$ETAPA_ENSINO, etapas),
    match(resultado$REDE_ENSINO, redes)
  ), ]
  row.names(resultado) <- NULL
  resultado
}

#' Distribuir matriculas projetadas da UF por rede de ensino
#'
#' Aplica participacoes fixas por rede aos totais projetados da UF. Apenas
#' creche, pre-escola, anos iniciais, anos finais e ensino medio sao incluidos.
#'
#' @param matriculas_uf Matriculas projetadas por UF e etapa, como retornado por
#'   [compor_matriculas_etapa_projetadas()].
#' @param participacoes_rede Participacoes retornadas por
#'   [calcular_participacoes_rede_uf()].
#'
#' @return Data frame de matriculas projetadas por UF, etapa e rede.
#' @export
distribuir_matriculas_uf_rede <- function(
  matriculas_uf,
  participacoes_rede
) {
  chaves <- c("SIGLA_UF", "ETAPA_ENSINO")
  validar_colunas(
    matriculas_uf,
    c("ANO", chaves, "NO_UF", "TOTAL_MATRICULAS"),
    "matriculas_uf"
  )
  validar_colunas(
    participacoes_rede,
    c(
      chaves, "REDE_ENSINO", "PARTICIPACAO_REDE", "ANO_REFERENCIA",
      "METODO_PARTICIPACAO", "FONTE_PARTICIPACAO", "USOU_FALLBACK"
    ),
    "participacoes_rede"
  )

  etapas <- c("CRE", "PRE", "AI", "AF", "EM")
  redes <- c("FEDERAL", "ESTADUAL", "MUNICIPAL", "PRIVADA")
  matriculas <- matriculas_uf[matriculas_uf$ETAPA_ENSINO %in% etapas, ]
  participacoes <- participacoes_rede[
    participacoes_rede$ETAPA_ENSINO %in% etapas &
      participacoes_rede$REDE_ENSINO %in% redes,
  ]

  if (anyNA(matriculas$TOTAL_MATRICULAS) || any(matriculas$TOTAL_MATRICULAS < 0)) {
    stop("As matriculas projetadas da UF devem ser nao negativas e sem NA.", call. = FALSE)
  }
  if (anyNA(participacoes$PARTICIPACAO_REDE) ||
      any(participacoes$PARTICIPACAO_REDE < 0) ||
      any(participacoes$PARTICIPACAO_REDE > 1)) {
    stop("As participacoes das redes devem estar entre zero e um e sem NA.", call. = FALSE)
  }
  if (anyDuplicated(participacoes[c(chaves, "REDE_ENSINO")])) {
    stop("Ha participacoes duplicadas por UF, etapa e rede.", call. = FALSE)
  }
  if (anyDuplicated(matriculas[c("ANO", chaves)])) {
    stop("Ha matriculas projetadas duplicadas por ano, UF e etapa.", call. = FALSE)
  }

  participacoes$NO_UF <- NULL
  resultado <- merge(
    matriculas,
    participacoes,
    by = chaves,
    all.x = TRUE
  )
  if (anyNA(resultado$REDE_ENSINO) || anyNA(resultado$PARTICIPACAO_REDE)) {
    stop("Ha matriculas projetadas da UF sem participacao por rede.", call. = FALSE)
  }

  resultado$TOTAL_MATRICULAS_UF <- resultado$TOTAL_MATRICULAS
  resultado$TOTAL_MATRICULAS <- resultado$TOTAL_MATRICULAS_UF *
    resultado$PARTICIPACAO_REDE
  resultado$TIPO_DADO_REDE <- "projetado_participacao_fixa"

  fechamento <- aggregate(
    resultado$TOTAL_MATRICULAS,
    by = resultado[c("ANO", chaves)],
    FUN = sum
  )
  totais_controle <- unique(matriculas[c("ANO", chaves, "TOTAL_MATRICULAS")])
  names(fechamento)[names(fechamento) == "x"] <- "SOMA_REDES"
  names(totais_controle)[names(totais_controle) == "TOTAL_MATRICULAS"] <- "TOTAL_CONTROLE"
  fechamento <- merge(fechamento, totais_controle, by = c("ANO", chaves), all = TRUE)
  if (anyNA(fechamento) ||
      any(abs(fechamento$SOMA_REDES - fechamento$TOTAL_CONTROLE) > 1e-8)) {
    stop("A projecao por rede nao fecha com o total da UF.", call. = FALSE)
  }

  resultado <- resultado[order(
    resultado$ANO,
    resultado$SIGLA_UF,
    match(resultado$ETAPA_ENSINO, etapas),
    match(resultado$REDE_ENSINO, redes)
  ), ]
  row.names(resultado) <- NULL
  resultado
}

#' Distribuir matriculas municipais projetadas por rede de ensino
#'
#' Aplica participacoes fixas por rede aos totais municipais projetados. Apenas
#' creche, pre-escola, anos iniciais, anos finais e ensino medio sao incluidos.
#'
#' @param matriculas_municipio Matriculas municipais projetadas e controladas
#'   pelos totais da UF.
#' @param participacoes_rede Participacoes retornadas por
#'   [calcular_participacoes_rede_municipio()].
#'
#' @return Data frame de matriculas municipais projetadas por etapa e rede.
#' @export
distribuir_matriculas_municipio_rede <- function(
  matriculas_municipio,
  participacoes_rede
) {
  chaves <- c("SIGLA_UF", "COD_MUN", "ETAPA_ENSINO")
  validar_colunas(
    matriculas_municipio,
    c("ANO", chaves, "NO_MUNICIPIO", "TOTAL_MATRICULAS"),
    "matriculas_municipio"
  )
  validar_colunas(
    participacoes_rede,
    c(
      chaves, "REDE_ENSINO", "PARTICIPACAO_REDE", "ANO_REFERENCIA",
      "METODO_PARTICIPACAO", "FONTE_PARTICIPACAO", "USOU_FALLBACK"
    ),
    "participacoes_rede"
  )

  etapas <- c("CRE", "PRE", "AI", "AF", "EM")
  redes <- c("FEDERAL", "ESTADUAL", "MUNICIPAL", "PRIVADA")
  matriculas <- matriculas_municipio[
    matriculas_municipio$ETAPA_ENSINO %in% etapas,
  ]
  participacoes <- participacoes_rede[
    participacoes_rede$ETAPA_ENSINO %in% etapas &
      participacoes_rede$REDE_ENSINO %in% redes,
  ]

  if (anyNA(matriculas$TOTAL_MATRICULAS) || any(matriculas$TOTAL_MATRICULAS < 0)) {
    stop("As matriculas municipais projetadas devem ser nao negativas e sem NA.", call. = FALSE)
  }
  if (anyNA(participacoes$PARTICIPACAO_REDE) ||
      any(participacoes$PARTICIPACAO_REDE < 0) ||
      any(participacoes$PARTICIPACAO_REDE > 1)) {
    stop("As participacoes das redes devem estar entre zero e um e sem NA.", call. = FALSE)
  }
  if (anyDuplicated(participacoes[c(chaves, "REDE_ENSINO")])) {
    stop("Ha participacoes duplicadas por municipio, etapa e rede.", call. = FALSE)
  }
  if (anyDuplicated(matriculas[c("ANO", chaves)])) {
    stop("Ha matriculas projetadas duplicadas por ano, municipio e etapa.", call. = FALSE)
  }

  participacoes$NO_MUNICIPIO <- NULL

  resultado <- merge(
    matriculas,
    participacoes,
    by = chaves,
    all.x = TRUE,
    suffixes = c("", "_PARTICIPACAO")
  )
  if (anyNA(resultado$REDE_ENSINO) || anyNA(resultado$PARTICIPACAO_REDE)) {
    stop("Ha matriculas municipais projetadas sem participacao por rede.", call. = FALSE)
  }

  resultado$TOTAL_MATRICULAS_MUNICIPIO <- resultado$TOTAL_MATRICULAS
  resultado$TOTAL_MATRICULAS <- resultado$TOTAL_MATRICULAS_MUNICIPIO *
    resultado$PARTICIPACAO_REDE
  resultado$TIPO_DADO_REDE <- "projetado_participacao_fixa"

  fechamento <- aggregate(
    resultado$TOTAL_MATRICULAS,
    by = resultado[c("ANO", chaves)],
    FUN = sum
  )
  nomes_controle <- unique(matriculas[c("ANO", chaves, "TOTAL_MATRICULAS")])
  names(fechamento)[names(fechamento) == "x"] <- "SOMA_REDES"
  names(nomes_controle)[names(nomes_controle) == "TOTAL_MATRICULAS"] <- "TOTAL_CONTROLE"
  fechamento <- merge(fechamento, nomes_controle, by = c("ANO", chaves), all = TRUE)
  if (anyNA(fechamento) ||
      any(abs(fechamento$SOMA_REDES - fechamento$TOTAL_CONTROLE) > 1e-8)) {
    stop("A projecao por rede nao fecha com o total municipal.", call. = FALSE)
  }

  resultado <- resultado[order(
    resultado$ANO,
    resultado$SIGLA_UF,
    resultado$COD_MUN,
    match(resultado$ETAPA_ENSINO, etapas),
    match(resultado$REDE_ENSINO, redes)
  ), ]
  row.names(resultado) <- NULL
  resultado
}

#' Projetar populacao municipal controlada pela projecao da UF
#'
#' Calcula a participacao de cada municipio na populacao da respectiva UF, por
#' idade simples, no ano-base. Essa participacao e aplicada a projecao da UF em
#' cada ano futuro. Por construcao, a soma dos municipios reproduz a populacao
#' projetada da UF em cada combinacao de ano e idade.
#'
#' @param populacao_municipal Estimativas municipais por idade simples, com as
#'   colunas `COD_MUN`, `SIGLA`, `ANO`, `IDADE` e `POPULACAO`.
#' @param projecao_uf Projecao das UFs por idade simples, com as colunas
#'   `SIGLA`, `ANO`, `IDADE` e `POPULACAO`.
#' @param anos Anos a retornar. Por padrao, de 2025 a 2036.
#' @param ano_base Ano usado para calcular as participacoes municipais.
#' @param idades Idades simples a projetar. Por padrao, de 0 a 19 anos.
#' @param tolerancia Tolerancia relativa usada para comparar, no ano-base, a
#'   soma municipal com a populacao da UF.
#'
#' @return Data frame com populacao municipal projetada por idade simples.
#' @export
projetar_populacao_municipal <- function(
  populacao_municipal,
  projecao_uf,
  anos = 2025:2036,
  ano_base = 2025,
  idades = 0:19,
  tolerancia = 1e-8
) {
  validar_colunas(
    populacao_municipal,
    c("COD_MUN", "SIGLA", "ANO", "IDADE", "POPULACAO"),
    "populacao_municipal"
  )
  validar_colunas(
    projecao_uf,
    c("SIGLA", "ANO", "IDADE", "POPULACAO"),
    "projecao_uf"
  )

  anos <- as.integer(anos)
  ano_base <- as.integer(ano_base)
  idades <- as.integer(idades)

  if (length(ano_base) != 1 || is.na(ano_base)) {
    stop("`ano_base` deve ser um unico ano inteiro.", call. = FALSE)
  }
  if (length(anos) == 0 || anyNA(anos) || any(anos < ano_base)) {
    stop("`anos` deve conter anos maiores ou iguais a `ano_base`.", call. = FALSE)
  }
  if (length(idades) == 0 || anyNA(idades) || any(idades < 0)) {
    stop("`idades` deve conter idades inteiras maiores ou iguais a zero.", call. = FALSE)
  }
  if (!is.numeric(tolerancia) || length(tolerancia) != 1 ||
      is.na(tolerancia) || tolerancia < 0) {
    stop("`tolerancia` deve ser um numero nao negativo.", call. = FALSE)
  }

  base <- populacao_municipal[
    populacao_municipal$ANO == ano_base &
      populacao_municipal$IDADE %in% idades,
  ]
  uf <- projecao_uf[
    projecao_uf$ANO %in% unique(c(ano_base, anos)) &
      projecao_uf$IDADE %in% idades,
    c("SIGLA", "ANO", "IDADE", "POPULACAO")
  ]

  if (nrow(base) == 0) {
    stop(sprintf("Nao ha populacao municipal para `ano_base = %s`.", ano_base), call. = FALSE)
  }
  if (nrow(uf) == 0) {
    stop("Nao ha projecao da UF para os anos e idades solicitados.", call. = FALSE)
  }
  if (anyNA(base[, c("COD_MUN", "SIGLA", "IDADE", "POPULACAO")]) ||
      anyNA(uf)) {
    stop("As populacoes municipal e da UF nao podem conter valores ausentes.", call. = FALSE)
  }
  if (any(base$POPULACAO < 0) || any(uf$POPULACAO < 0)) {
    stop("As populacoes municipal e da UF devem ser nao negativas.", call. = FALSE)
  }

  chave_base <- paste(base$COD_MUN, base$IDADE, sep = "\r")
  chave_uf <- paste(uf$SIGLA, uf$ANO, uf$IDADE, sep = "\r")
  if (anyDuplicated(chave_base)) {
    stop("Ha chaves duplicadas de municipio e idade no ano-base.", call. = FALSE)
  }
  if (anyDuplicated(chave_uf)) {
    stop("Ha chaves duplicadas de UF, ano e idade na projecao.", call. = FALSE)
  }

  anos_ausentes <- setdiff(unique(c(ano_base, anos)), unique(uf$ANO))
  if (length(anos_ausentes) > 0) {
    stop(
      sprintf(
        "A projecao da UF nao contem os anos: %s.",
        paste(anos_ausentes, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  totais_base <- aggregate(
    base$POPULACAO,
    by = base[c("SIGLA", "IDADE")],
    FUN = sum,
    na.rm = TRUE
  )
  names(totais_base)[names(totais_base) == "x"] <- "POPULACAO_MUNICIPIOS"

  uf_base <- uf[uf$ANO == ano_base, c("SIGLA", "IDADE", "POPULACAO")]
  names(uf_base)[names(uf_base) == "POPULACAO"] <- "POPULACAO_UF"
  comparacao_base <- merge(
    totais_base,
    uf_base,
    by = c("SIGLA", "IDADE"),
    all = TRUE
  )

  if (anyNA(comparacao_base)) {
    stop("Ha combinacoes de UF e idade sem correspondencia no ano-base.", call. = FALSE)
  }
  diferenca <- abs(
    comparacao_base$POPULACAO_MUNICIPIOS - comparacao_base$POPULACAO_UF
  )
  limite <- tolerancia * pmax(1, abs(comparacao_base$POPULACAO_UF))
  if (any(diferenca > limite)) {
    stop(
      "A soma municipal nao coincide com a populacao da UF no ano-base.",
      call. = FALSE
    )
  }
  if (any(totais_base$POPULACAO_MUNICIPIOS <= 0)) {
    stop("A populacao total da UF por idade deve ser maior que zero.", call. = FALSE)
  }

  base <- merge(base, totais_base, by = c("SIGLA", "IDADE"), all.x = TRUE)
  base$PARTICIPACAO_UF <- base$POPULACAO / base$POPULACAO_MUNICIPIOS

  colunas_base <- c("COD_MUN", "SIGLA", "IDADE", "PARTICIPACAO_UF")
  if ("NO_MUNICIPIO" %in% names(base)) {
    colunas_base <- c("COD_MUN", "NO_MUNICIPIO", "SIGLA", "IDADE", "PARTICIPACAO_UF")
  }

  resultado <- merge(
    base[, colunas_base],
    uf[uf$ANO %in% anos, ],
    by = c("SIGLA", "IDADE"),
    all.x = TRUE
  )
  if (anyNA(resultado$POPULACAO)) {
    stop("Ha municipios sem projecao da UF correspondente.", call. = FALSE)
  }

  resultado$POPULACAO <- resultado$PARTICIPACAO_UF * resultado$POPULACAO
  resultado$ANO_BASE <- as.integer(ano_base)
  resultado$METODO <- sprintf(
    "participacao_fixa_uf_idade_%s",
    ano_base
  )
  resultado$TIPO_DADO <- ifelse(
    resultado$ANO == ano_base,
    "estimativa",
    "projecao_controlada"
  )

  colunas <- c("COD_MUN", "SIGLA", "ANO", "IDADE", "POPULACAO")
  if ("NO_MUNICIPIO" %in% names(resultado)) {
    colunas <- c("COD_MUN", "NO_MUNICIPIO", "SIGLA", "ANO", "IDADE", "POPULACAO")
  }
  colunas <- c(
    colunas,
    "PARTICIPACAO_UF", "ANO_BASE", "METODO", "TIPO_DADO"
  )

  resultado <- resultado[order(resultado$COD_MUN, resultado$ANO, resultado$IDADE), colunas]
  row.names(resultado) <- NULL
  resultado
}

#' Agregar populacao municipal nas faixas escolares
#'
#' @param populacao_idade Populacao municipal por idade simples, como retornada
#'   por [projetar_populacao_municipal()].
#'
#' @return Data frame com populacao municipal por etapa/faixa escolar.
#' @export
agregar_populacao_municipal_etapa <- function(populacao_idade) {
  validar_colunas(
    populacao_idade,
    c("COD_MUN", "SIGLA", "ANO", "IDADE", "POPULACAO"),
    "populacao_idade"
  )

  dados <- populacao_idade[populacao_idade$IDADE >= 0 & populacao_idade$IDADE <= 19, ]
  dados$ETAPA_ENSINO <- etapa_ensino_idade(dados$IDADE)

  chaves <- c("COD_MUN", "SIGLA", "ANO", "ETAPA_ENSINO")
  opcionais <- c("NO_MUNICIPIO", "ANO_BASE", "METODO", "TIPO_DADO")
  chaves <- c(chaves, opcionais[opcionais %in% names(dados)])

  resultado <- aggregate(
    dados$POPULACAO,
    by = dados[chaves],
    FUN = sum,
    na.rm = TRUE
  )
  names(resultado)[names(resultado) == "x"] <- "POPULACAO"
  resultado$ETAPA_ENSINO_NOME <- nome_etapa_ensino(resultado$ETAPA_ENSINO)

  colunas_iniciais <- c("COD_MUN", "SIGLA")
  if ("NO_MUNICIPIO" %in% names(resultado)) {
    colunas_iniciais <- c("COD_MUN", "NO_MUNICIPIO", "SIGLA")
  }
  colunas <- c(
    colunas_iniciais,
    "ETAPA_ENSINO", "ETAPA_ENSINO_NOME", "ANO", "POPULACAO",
    opcionais[opcionais %in% names(resultado) & opcionais != "NO_MUNICIPIO"]
  )

  resultado <- resultado[
    order(resultado$COD_MUN, resultado$ANO, resultado$ETAPA_ENSINO),
    colunas
  ]
  row.names(resultado) <- NULL
  resultado
}

#' Calcular indicadores municipais observados de matricula
#'
#' Aplica aos municipios o mesmo calculo usado para as UFs.
#'
#' @param matriculas Matriculas municipais por etapa e faixa etaria.
#' @param populacao Populacao municipal por etapa/faixa escolar.
#' @param anos Anos observados a considerar.
#' @param matriculas_faixaetaria Matriculas municipais totais por faixa etaria.
#'
#' @return Data frame com indicadores observados por municipio.
#' @export
calcular_indicadores_matricula_observados_municipio <- function(
  matriculas,
  populacao,
  anos = 2016:2025,
  matriculas_faixaetaria = NULL
) {
  validar_colunas(
    matriculas,
    c("COD_MUN", "NO_MUNICIPIO", "ANO", "ETAPA_ENSINO", "FAIXA_ETARIA", "QT_MAT"),
    "matriculas"
  )
  validar_colunas(
    populacao,
    c("COD_MUN", "SIGLA", "ANO", "ETAPA_ENSINO", "POPULACAO"),
    "populacao"
  )

  nomes_municipios <- unique(matriculas[, c("COD_MUN", "NO_MUNICIPIO")])
  if (anyDuplicated(nomes_municipios$COD_MUN)) {
    stop("Ha codigos municipais associados a mais de um nome.", call. = FALSE)
  }

  matriculas_uf <- matriculas
  matriculas_uf$NO_UF <- matriculas_uf$COD_MUN

  populacao_uf <- populacao
  populacao_uf$LOCAL <- populacao_uf$COD_MUN

  faixa_uf <- matriculas_faixaetaria
  if (!is.null(faixa_uf)) {
    validar_colunas(
      faixa_uf,
      c("COD_MUN", "ANO", "FAIXA_ETARIA", "QT_MAT"),
      "matriculas_faixaetaria"
    )
    faixa_uf$NO_UF <- faixa_uf$COD_MUN
  }

  resultado <- calcular_indicadores_matricula_observados(
    matriculas = matriculas_uf,
    populacao = populacao_uf,
    anos = anos,
    matriculas_faixaetaria = faixa_uf
  )
  names(resultado)[names(resultado) == "NO_UF"] <- "COD_MUN"
  resultado$NO_MUNICIPIO <- nomes_municipios$NO_MUNICIPIO[
    match(resultado$COD_MUN, nomes_municipios$COD_MUN)
  ]

  mover_coluna_municipio(resultado)
}

#' Projetar indicadores municipais de matricula
#'
#' Aplica aos municipios as mesmas trajetorias de metas usadas pelas UFs.
#' A populacao municipal deve estar previamente controlada pela projecao da UF.
#'
#' @param indicadores_observados Indicadores municipais observados.
#' @param populacao Populacao municipal projetada por etapa/faixa escolar.
#' @param metas Metas dos indicadores, no mesmo formato usado por
#'   [projetar_indicadores_matricula()].
#' @param anos Anos a projetar.
#' @param ano_base Ano observado usado como ponto inicial.
#' @param lim Argumento mantido por compatibilidade com a funcao estadual.
#'
#' @return Data frame com indicadores e matriculas municipais preliminares.
#' @export
projetar_indicadores_matricula_municipio <- function(
  indicadores_observados,
  populacao,
  metas,
  anos = 2026:2036,
  ano_base = 2025,
  lim = 100
) {
  validar_colunas(
    indicadores_observados,
    c("COD_MUN", "NO_MUNICIPIO", "SIGLA_UF", "ANO"),
    "indicadores_observados"
  )
  validar_colunas(
    populacao,
    c("COD_MUN", "SIGLA", "ETAPA_ENSINO", "ANO", "POPULACAO"),
    "populacao"
  )

  nomes_municipios <- unique(
    indicadores_observados[, c("COD_MUN", "NO_MUNICIPIO")]
  )
  indicadores_uf <- indicadores_observados
  indicadores_uf$NO_UF <- indicadores_uf$COD_MUN

  populacao_uf <- populacao
  populacao_uf$LOCAL <- populacao_uf$COD_MUN

  resultado <- projetar_indicadores_matricula(
    indicadores_observados = indicadores_uf,
    populacao = populacao_uf,
    metas = metas,
    anos = anos,
    ano_base = ano_base,
    lim = lim
  )
  names(resultado)[names(resultado) == "NO_UF"] <- "COD_MUN"
  resultado$NO_MUNICIPIO <- nomes_municipios$NO_MUNICIPIO[
    match(resultado$COD_MUN, nomes_municipios$COD_MUN)
  ]

  mover_coluna_municipio(resultado)
}

#' Compor matriculas municipais preliminares por etapa
#'
#' @param indicadores_matricula_projetados Indicadores municipais projetados.
#'
#' @return Data frame com matrículas municipais preliminares por etapa.
#' @export
compor_matriculas_etapa_projetadas_municipio <- function(
  indicadores_matricula_projetados
) {
  validar_colunas(
    indicadores_matricula_projetados,
    c("COD_MUN", "NO_MUNICIPIO", "SIGLA_UF"),
    "indicadores_matricula_projetados"
  )

  nomes_municipios <- unique(
    indicadores_matricula_projetados[, c("COD_MUN", "NO_MUNICIPIO")]
  )
  indicadores_uf <- indicadores_matricula_projetados
  indicadores_uf$NO_UF <- indicadores_uf$COD_MUN

  resultado <- compor_matriculas_etapa_projetadas(indicadores_uf)
  names(resultado)[names(resultado) == "NO_UF"] <- "COD_MUN"
  resultado$NO_MUNICIPIO <- nomes_municipios$NO_MUNICIPIO[
    match(resultado$COD_MUN, nomes_municipios$COD_MUN)
  ]

  mover_coluna_municipio(resultado)
}

#' Controlar projecao municipal pelos totais da UF
#'
#' Multiplica a projecao preliminar de cada municipio por um fator comum a sua
#' UF, etapa e ano. O fator e a razao entre a matricula projetada da UF e a soma
#' das projecoes municipais preliminares. Assim, a soma municipal final
#' reproduz exatamente o controle estadual.
#'
#' @param matriculas_municipio Matriculas municipais preliminares por etapa.
#' @param matriculas_uf Matriculas projetadas por UF e etapa.
#'
#' @return Data frame com projecao preliminar, totais agregados da UF, fator de
#'   ajuste, desvio relativo antes do controle e projecao municipal controlada.
#' @export
controlar_projecao_matriculas_municipio <- function(
  matriculas_municipio,
  matriculas_uf
) {
  chaves <- c("ANO", "SIGLA_UF", "ETAPA_ENSINO")
  validar_colunas(
    matriculas_municipio,
    c(chaves, "COD_MUN", "NO_MUNICIPIO", "TOTAL_MATRICULAS"),
    "matriculas_municipio"
  )
  validar_colunas(
    matriculas_uf,
    c(chaves, "TOTAL_MATRICULAS"),
    "matriculas_uf"
  )

  if (anyNA(matriculas_municipio$TOTAL_MATRICULAS) ||
      any(matriculas_municipio$TOTAL_MATRICULAS < 0)) {
    stop("As matriculas municipais preliminares devem ser nao negativas e sem NA.", call. = FALSE)
  }
  if (anyNA(matriculas_uf$TOTAL_MATRICULAS) ||
      any(matriculas_uf$TOTAL_MATRICULAS < 0)) {
    stop("As matriculas projetadas da UF devem ser nao negativas e sem NA.", call. = FALSE)
  }

  soma_municipal <- aggregate(
    matriculas_municipio$TOTAL_MATRICULAS,
    by = matriculas_municipio[chaves],
    FUN = sum,
    na.rm = TRUE
  )
  names(soma_municipal)[names(soma_municipal) == "x"] <- "TOTAL_PRELIMINAR_UF"

  controle_uf <- aggregate(
    matriculas_uf$TOTAL_MATRICULAS,
    by = matriculas_uf[chaves],
    FUN = sum,
    na.rm = TRUE
  )
  names(controle_uf)[names(controle_uf) == "x"] <- "TOTAL_CONTROLE_UF"

  fatores <- merge(soma_municipal, controle_uf, by = chaves, all = TRUE)
  if (anyNA(fatores)) {
    stop("Ha combinacoes de UF, etapa e ano sem controle correspondente.", call. = FALSE)
  }
  impossivel <- fatores$TOTAL_PRELIMINAR_UF == 0 &
    fatores$TOTAL_CONTROLE_UF > 0
  if (any(impossivel)) {
    stop(
      "Nao e possivel ajustar um total municipal preliminar zero para um controle positivo.",
      call. = FALSE
    )
  }

  fatores$FATOR_AJUSTE_UF <- ifelse(
    fatores$TOTAL_PRELIMINAR_UF == 0,
    1,
    fatores$TOTAL_CONTROLE_UF / fatores$TOTAL_PRELIMINAR_UF
  )

  resultado <- merge(
    matriculas_municipio,
    fatores[, c(
      chaves,
      "TOTAL_PRELIMINAR_UF",
      "TOTAL_CONTROLE_UF",
      "FATOR_AJUSTE_UF"
    )],
    by = chaves,
    all.x = TRUE
  )
  resultado$MATRICULAS_PRELIMINARES <- resultado$TOTAL_MATRICULAS
  resultado$DESVIO_RELATIVO_UF <- resultado$FATOR_AJUSTE_UF - 1
  resultado$TOTAL_MATRICULAS <- resultado$MATRICULAS_PRELIMINARES *
    resultado$FATOR_AJUSTE_UF
  resultado$METODO_AJUSTE <- "controle_uf_etapa_ano"
  resultado$TIPO_DADO <- "projetado_controlado"

  resultado <- resultado[
    order(
      resultado$ANO,
      resultado$SIGLA_UF,
      resultado$COD_MUN,
      resultado$ETAPA_ENSINO
    ),
  ]
  row.names(resultado) <- NULL
  resultado
}

#' Projetar matriculas municipais controladas
#'
#' Executa a projecao de indicadores, a composicao por etapa e o controle pelos
#' totais projetados da UF.
#'
#' @inheritParams projetar_indicadores_matricula_municipio
#' @param matriculas_uf Matriculas projetadas por UF e etapa.
#'
#' @return Data frame com matriculas municipais controladas por UF, etapa e ano.
#' @export
projetar_matriculas_municipio <- function(
  indicadores_observados,
  populacao,
  metas,
  matriculas_uf,
  anos = 2026:2036,
  ano_base = 2025,
  lim = 100
) {
  indicadores <- projetar_indicadores_matricula_municipio(
    indicadores_observados = indicadores_observados,
    populacao = populacao,
    metas = metas,
    anos = anos,
    ano_base = ano_base,
    lim = lim
  )
  preliminares <- compor_matriculas_etapa_projetadas_municipio(indicadores)
  controlar_projecao_matriculas_municipio(preliminares, matriculas_uf)
}

etapa_ensino_idade <- function(idade) {
  resultado <- rep(NA_character_, length(idade))
  resultado[idade >= 0 & idade <= 3] <- "CRE"
  resultado[idade >= 4 & idade <= 5] <- "PRE"
  resultado[idade >= 6 & idade <= 10] <- "AI"
  resultado[idade >= 11 & idade <= 14] <- "AF"
  resultado[idade >= 15 & idade <= 17] <- "EM"
  resultado[idade >= 18 & idade <= 19] <- "POS_EM"
  resultado
}

nome_etapa_ensino <- function(etapa) {
  nomes <- c(
    CRE = "Creche",
    PRE = "Pre-escola",
    AI = "Anos iniciais",
    AF = "Anos finais",
    EM = "Ensino medio",
    POS_EM = "Pos-ensino medio"
  )
  unname(nomes[etapa])
}

mover_coluna_municipio <- function(dados) {
  inicio <- c("ANO", "SIGLA_UF", "COD_MUN", "NO_MUNICIPIO")
  inicio <- inicio[inicio %in% names(dados)]
  dados[, c(inicio, setdiff(names(dados), inicio)), drop = FALSE]
}

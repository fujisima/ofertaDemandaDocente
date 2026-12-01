ler_municipios_capital_rm <- function(
  path = "data-raw/Composicao_RM_2025_v2.xls"
) {
  if (!file.exists(path)) {
    stop(sprintf("Arquivo `%s` nao encontrado.", path), call. = FALSE)
  }

  composicao_rm <- readxl::read_excel(
    path,
    sheet = "Regiões Metropolitanas",
    col_types = "text"
  )

  validar_colunas(
    composicao_rm,
    c("SIGLA_UF", "COD_MUN", "NOME_MUN"),
    "composicao_rm"
  )

  capitais_ufs_sem_rm <- tibble::tibble(
    SIGLA_UF = c("AC", "DF", "MT", "MS", "PI"),
    COD_MUN = c("1200401", "5300108", "5103403", "5002704", "2211001"),
    NOME_MUN = c(
      "Rio Branco",
      "Brasília",
      "Cuiabá",
      "Campo Grande",
      "Teresina"
    ),
    CRITERIO_LOCALIZACAO = "Capital"
  )

  municipios_rm <- composicao_rm |>
    dplyr::select(SIGLA_UF, COD_MUN, NOME_MUN) |>
    dplyr::mutate(CRITERIO_LOCALIZACAO = "Região metropolitana")

  resultado <- dplyr::bind_rows(
    municipios_rm,
    capitais_ufs_sem_rm
  ) |>
    dplyr::mutate(
      COD_MUN = as.character(COD_MUN),
      GRUPO_LOCALIZACAO = "Capital"
    ) |>
    dplyr::distinct(SIGLA_UF, COD_MUN, .keep_all = TRUE) |>
    dplyr::arrange(SIGLA_UF, COD_MUN)

  codigos_duplicados <- resultado |>
    dplyr::count(COD_MUN, name = "n") |>
    dplyr::filter(n > 1)

  if (nrow(codigos_duplicados) > 0) {
    stop(
      "Ha codigos de municipio associados a mais de uma UF.",
      call. = FALSE
    )
  }

  resultado
}

ler_matriculas_em_municipio_2025 <- function(con = NULL) {
  if (is.null(con)) {
    con <- motherduck_connect()
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  }

  resultado <- motherduck_read_sql(
    sql_path("matriculas_em_municipio_2025.sql"),
    con = con
  )

  validar_colunas(
    resultado,
    c(
      "ANO", "NO_UF", "COD_MUN", "QT_MAT_EM_TOTAL",
      "QT_MAT_EM_PROPEDEUTICO", "QT_MAT_EM_EPT"
    ),
    "matriculas_em_municipio_2025"
  )

  resultado
}

calcular_percentuais_em_localizacao <- function(
  matriculas_em_municipio,
  municipios_capital_rm
) {
  validar_colunas(
    matriculas_em_municipio,
    c(
      "ANO", "NO_UF", "COD_MUN",
      "QT_MAT_EM_PROPEDEUTICO", "QT_MAT_EM_EPT"
    ),
    "matriculas_em_municipio"
  )
  validar_colunas(
    municipios_capital_rm,
    c("COD_MUN"),
    "municipios_capital_rm"
  )

  codigos_capital_rm <- unique(as.character(municipios_capital_rm$COD_MUN))

  matriculas_em_municipio |>
    dplyr::mutate(
      COD_MUN = as.character(COD_MUN),
      GRUPO_LOCALIZACAO = dplyr::if_else(
        COD_MUN %in% codigos_capital_rm,
        "Capital",
        "Interior"
      )
    ) |>
    dplyr::group_by(ANO, NO_UF, GRUPO_LOCALIZACAO) |>
    dplyr::summarise(
      QT_MAT_EM_PROPEDEUTICO = sum(QT_MAT_EM_PROPEDEUTICO, na.rm = TRUE),
      QT_MAT_EM_EPT = sum(QT_MAT_EM_EPT, na.rm = TRUE),
      .groups = "drop"
    ) |>
    tidyr::complete(
      tidyr::nesting(ANO, NO_UF),
      GRUPO_LOCALIZACAO = c("Capital", "Interior"),
      fill = list(
        QT_MAT_EM_PROPEDEUTICO = 0,
        QT_MAT_EM_EPT = 0
      )
    ) |>
    dplyr::mutate(
      QT_MAT_EM_TOTAL = QT_MAT_EM_PROPEDEUTICO + QT_MAT_EM_EPT,
      P_EM_PROPEDEUTICO = dplyr::if_else(
        QT_MAT_EM_TOTAL > 0,
        QT_MAT_EM_PROPEDEUTICO / QT_MAT_EM_TOTAL,
        NA_real_
      ),
      P_EM_EPT = dplyr::if_else(
        QT_MAT_EM_TOTAL > 0,
        QT_MAT_EM_EPT / QT_MAT_EM_TOTAL,
        NA_real_
      )
    ) |>
    dplyr::arrange(
      ANO,
      NO_UF,
      match(GRUPO_LOCALIZACAO, c("Capital", "Interior"))
    )
}

criar_metas_percentual_ept <- function(
  percentual_ept = 50,
  incremento_acima_meta = 10,
  ano_target = 2036,
  limite = 100
) {
  parametros <- c(
    percentual_ept,
    incremento_acima_meta,
    ano_target,
    limite
  )
  if (
    any(lengths(list(
      percentual_ept,
      incremento_acima_meta,
      ano_target,
      limite
    )) != 1) ||
      !is.numeric(parametros) ||
      anyNA(parametros) ||
      any(!is.finite(parametros))
  ) {
    stop("Os parametros da meta de EPT devem ser numeros unicos e finitos.", call. = FALSE)
  }
  if (
    percentual_ept < 0 ||
      incremento_acima_meta < 0 ||
      limite <= 0 ||
      limite > 100 ||
      percentual_ept > limite
  ) {
    stop(
      paste(
        "A meta e o incremento devem ser nao negativos; o limite deve estar",
        "entre 0 e 100 e a meta deve respeitar o limite."
      ),
      call. = FALSE
    )
  }

  data.frame(
    ANO_TARGET = as.integer(ano_target),
    META_PERCENTUAL_EPT = as.numeric(percentual_ept),
    INCREMENTO_ACIMA_META = as.numeric(incremento_acima_meta),
    LIMITE_PERCENTUAL_EPT = as.numeric(limite),
    stringsAsFactors = FALSE
  )
}

projetar_percentuais_ept <- function(
  percentuais_observados,
  metas,
  anos = 2026:2036,
  ano_base = 2025
) {
  chaves <- c("NO_UF", "GRUPO_LOCALIZACAO")
  validar_colunas(
    percentuais_observados,
    c("ANO", chaves, "P_EM_PROPEDEUTICO", "P_EM_EPT"),
    "percentuais_observados"
  )
  validar_colunas(
    metas,
    c(
      "ANO_TARGET", "META_PERCENTUAL_EPT",
      "INCREMENTO_ACIMA_META", "LIMITE_PERCENTUAL_EPT"
    ),
    "metas"
  )

  if (
    length(ano_base) != 1 ||
      !is.numeric(ano_base) ||
      is.na(ano_base) ||
      !is.finite(ano_base)
  ) {
    stop("`ano_base` deve ser um unico ano numerico e finito.", call. = FALSE)
  }
  if (
    !is.numeric(anos) || anyNA(anos) || any(!is.finite(anos)) ||
      any(anos <= ano_base) || anyDuplicated(anos)
  ) {
    stop("`anos` deve conter anos numericos posteriores ao ano-base.", call. = FALSE)
  }
  if (nrow(metas) != 1) {
    stop("`metas` deve ter exatamente uma linha.", call. = FALSE)
  }
  if (
    anyNA(metas) ||
      metas$ANO_TARGET <= ano_base ||
      metas$META_PERCENTUAL_EPT < 0 ||
      metas$INCREMENTO_ACIMA_META < 0 ||
      metas$LIMITE_PERCENTUAL_EPT <= 0 ||
      metas$LIMITE_PERCENTUAL_EPT > 100 ||
      metas$META_PERCENTUAL_EPT > metas$LIMITE_PERCENTUAL_EPT
  ) {
    stop("A tabela de metas de EPT possui parametros invalidos.", call. = FALSE)
  }
  if (any(anos > metas$ANO_TARGET)) {
    stop("Os anos projetados nao podem ultrapassar o ano da meta.", call. = FALSE)
  }

  observados_base <- percentuais_observados |>
    dplyr::filter(ANO == ano_base)
  if (nrow(observados_base) == 0) {
    stop(
      sprintf("Nao ha percentuais de EPT observados para %s.", ano_base),
      call. = FALSE
    )
  }

  chaves_observadas <- observados_base |>
    dplyr::count(dplyr::across(dplyr::all_of(chaves)), name = "n")
  if (any(chaves_observadas$n != 1)) {
    stop(
      "Os percentuais observados devem ter uma linha por UF e grupo.",
      call. = FALSE
    )
  }

  pares_incompletos <- xor(
    is.na(observados_base$P_EM_PROPEDEUTICO),
    is.na(observados_base$P_EM_EPT)
  )
  disponiveis <- !is.na(observados_base$P_EM_EPT)
  if (
    any(pares_incompletos) ||
      any(observados_base$P_EM_EPT[disponiveis] < 0) ||
      any(observados_base$P_EM_EPT[disponiveis] > 1) ||
      any(abs(
        observados_base$P_EM_EPT[disponiveis] +
          observados_base$P_EM_PROPEDEUTICO[disponiveis] - 1
      ) > 1e-8)
  ) {
    stop(
      "Os percentuais observados devem estar entre 0 e 1 e somar 1.",
      call. = FALSE
    )
  }

  base_com_meta <- observados_base |>
    dplyr::mutate(
      ANO_TARGET = metas$ANO_TARGET,
      META_PERCENTUAL_EPT = metas$META_PERCENTUAL_EPT,
      INCREMENTO_ACIMA_META = metas$INCREMENTO_ACIMA_META,
      LIMITE_PERCENTUAL_EPT = metas$LIMITE_PERCENTUAL_EPT,
      META_PROPORCAO_EPT = META_PERCENTUAL_EPT / 100,
      INCREMENTO_PROPORCAO = INCREMENTO_ACIMA_META / 100,
      LIMITE_PROPORCAO_EPT = LIMITE_PERCENTUAL_EPT / 100,
      P_EM_EPT_TARGET = dplyr::case_when(
        is.na(P_EM_EPT) ~ NA_real_,
        P_EM_EPT < META_PROPORCAO_EPT ~ META_PROPORCAO_EPT,
        TRUE ~ pmin(P_EM_EPT + INCREMENTO_PROPORCAO, LIMITE_PROPORCAO_EPT)
      ),
      P_EM_EPT_BASE = P_EM_EPT
    )

  tidyr::crossing(
    base_com_meta,
    ANO_PROJETADO = as.integer(anos)
  ) |>
    dplyr::mutate(
      ANO = ANO_PROJETADO,
      P_EM_EPT = P_EM_EPT_BASE +
        (P_EM_EPT_TARGET - P_EM_EPT_BASE) *
          (ANO - ano_base) / (ANO_TARGET - ano_base),
      P_EM_PROPEDEUTICO = 1 - P_EM_EPT
    ) |>
    dplyr::select(
      ANO,
      dplyr::all_of(chaves),
      P_EM_PROPEDEUTICO,
      P_EM_EPT,
      P_EM_EPT_BASE,
      P_EM_EPT_TARGET,
      ANO_TARGET,
      META_PERCENTUAL_EPT,
      INCREMENTO_ACIMA_META,
      LIMITE_PERCENTUAL_EPT
    ) |>
    dplyr::arrange(
      ANO,
      NO_UF,
      match(GRUPO_LOCALIZACAO, c("Capital", "Interior"))
    )
}

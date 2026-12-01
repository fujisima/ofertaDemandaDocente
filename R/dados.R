#' Ler dados de matricula por faixa etaria
#'
#' @param fonte Fonte dos dados. Use `"pacote"` para ler o snapshot Parquet
#'   instalado com o pacote ou `"motherduck"` para consultar o MotherDuck.
#' @param con Conexao opcional com MotherDuck. Usada apenas quando
#'   `fonte = "motherduck"`. Se omitida, uma nova conexao sera aberta e fechada
#'   automaticamente. Se informada sem `fonte`, a fonte MotherDuck sera usada.
#'
#' @return Data frame com matriculas por UF, ano e faixa etaria. As colunas
#'   `ETAPA_ENSINO` e `ETAPA_ENSINO_NOME` sao preenchidas com `NA`, pois os
#'   dados nao possuem recorte por etapa de ensino.
#' @export
ler_matricula_faixaetaria <- function(fonte = c("pacote", "motherduck"), con = NULL) {
  if (!missing(fonte) && missing(con) && inherits(fonte, "DBIConnection")) {
    con <- fonte
    fonte <- "motherduck"
  }

  if (!missing(con) && missing(fonte)) {
    fonte <- "motherduck"
  }

  fonte <- match.arg(fonte)

  if (identical(fonte, "pacote")) {
    return(read_package_parquet("matricula_faixaetaria.parquet"))
  }

  if (is.null(con)) {
    con <- motherduck_connect()
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  }

  motherduck_read_sql(sql_path("matricula_faixaetaria.sql"), con = con)
}

#' Ler dados de matricula por faixa etaria e etapa de ensino
#'
#' @param fonte Fonte dos dados. Use `"pacote"` para ler o snapshot Parquet
#'   instalado com o pacote ou `"motherduck"` para consultar o MotherDuck.
#' @param con Conexao opcional com MotherDuck. Usada apenas quando
#'   `fonte = "motherduck"`. Se omitida, uma nova conexao sera aberta e fechada
#'   automaticamente. Se informada sem `fonte`, a fonte MotherDuck sera usada.
#'
#' @return Data frame com matriculas por UF, etapa de ensino, ano e faixa etaria.
#' @export
ler_matricula_faixaetaria_etapa <- function(fonte = c("pacote", "motherduck"), con = NULL) {
  if (!missing(fonte) && missing(con) && inherits(fonte, "DBIConnection")) {
    con <- fonte
    fonte <- "motherduck"
  }

  if (!missing(con) && missing(fonte)) {
    fonte <- "motherduck"
  }

  fonte <- match.arg(fonte)

  if (identical(fonte, "pacote")) {
    return(read_package_parquet("matricula_faixaetaria_etapa.parquet"))
  }

  if (is.null(con)) {
    con <- motherduck_connect()
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  }

  motherduck_read_sql(sql_path("matricula_faixaetaria_etapa.sql"), con = con)
}

#' Ler matriculas municipais por faixa etaria
#'
#' @param con Conexao opcional com MotherDuck. Se omitida, uma nova conexao
#'   sera aberta e fechada automaticamente.
#'
#' @return Data frame com matriculas por municipio, ano e faixa etaria.
#' @export
ler_matricula_municipio_faixaetaria <- function(con = NULL) {
  if (is.null(con)) {
    con <- motherduck_connect()
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  }

  motherduck_read_sql(
    sql_path("matricula_municipio_faixaetaria.sql"),
    con = con
  )
}

#' Ler matriculas municipais por faixa etaria e etapa
#'
#' @param con Conexao opcional com MotherDuck. Se omitida, uma nova conexao
#'   sera aberta e fechada automaticamente.
#'
#' @return Data frame com matriculas por municipio, etapa, ano e faixa etaria.
#' @export
ler_matricula_municipio_faixaetaria_etapa <- function(con = NULL) {
  if (is.null(con)) {
    con <- motherduck_connect()
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  }

  motherduck_read_sql(
    sql_path("matricula_municipio_faixaetaria_etapa.sql"),
    con = con
  )
}

#' Ler dados de projecao populacional do IBGE
#'
#' @param fonte Fonte dos dados. Use `"pacote"` para ler o snapshot Parquet
#'   instalado com o pacote ou `"motherduck"` para consultar o MotherDuck.
#' @param con Conexao opcional com MotherDuck. Usada apenas quando
#'   `fonte = "motherduck"`. Se omitida, uma nova conexao sera aberta e fechada
#'   automaticamente. Se informada sem `fonte`, a fonte MotherDuck sera usada.
#'
#' @return Data frame com populacao projetada por UF, faixa escolar esperada e ano.
#' @export
ler_projecao_populacional_ibge <- function(fonte = c("pacote", "motherduck"), con = NULL) {
  if (!missing(fonte) && missing(con) && inherits(fonte, "DBIConnection")) {
    con <- fonte
    fonte <- "motherduck"
  }

  if (!missing(con) && missing(fonte)) {
    fonte <- "motherduck"
  }

  fonte <- match.arg(fonte)

  if (identical(fonte, "pacote")) {
    return(read_package_parquet("projecao_populacional_ibge.parquet"))
  }

  if (is.null(con)) {
    con <- motherduck_connect()
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  }

  motherduck_read_sql(sql_path("projecao_populacional.sql"), con = con)
}

#' Ler projecao populacional das UFs por idade simples
#'
#' @param con Conexao opcional com MotherDuck. Se omitida, uma nova conexao
#'   sera aberta e fechada automaticamente.
#'
#' @return Data frame com projecao populacional por UF, idade simples e ano.
#' @export
ler_projecao_populacional_uf_idade <- function(con = NULL) {
  if (is.null(con)) {
    con <- motherduck_connect()
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  }

  motherduck_read_sql(
    sql_path("projecao_populacional_uf_idade.sql"),
    con = con
  )
}

#' Ler estimativas populacionais municipais por idade simples
#'
#' Le as estimativas populacionais municipais disponiveis entre 2000 e 2025.
#' Diferentemente da projecao populacional por UF, esta serie nao possui anos
#' posteriores a 2025.
#'
#' @param con Conexao opcional com MotherDuck. Se omitida, uma nova conexao
#'   sera aberta e fechada automaticamente.
#'
#' @return Data frame com codigo do municipio, UF, ano, idade simples e
#'   populacao estimada.
#' @export
ler_estimativa_populacional_municipio_idade <- function(con = NULL) {
  if (is.null(con)) {
    con <- motherduck_connect()
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  }

  motherduck_read_sql(
    sql_path("estimativa_populacional_municipio_idade.sql"),
    con = con
  )
}

#' Ler estimativas populacionais municipais por etapa de ensino
#'
#' Agrega as estimativas municipais por idade simples nas mesmas faixas
#' escolares usadas pela projecao populacional por UF. A serie municipal esta
#' disponivel somente entre 2000 e 2025.
#'
#' @param con Conexao opcional com MotherDuck. Se omitida, uma nova conexao
#'   sera aberta e fechada automaticamente.
#'
#' @return Data frame com codigo do municipio, UF, etapa de ensino, ano e
#'   populacao estimada.
#' @export
ler_estimativa_populacional_municipio <- function(con = NULL) {
  if (is.null(con)) {
    con <- motherduck_connect()
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  }

  motherduck_read_sql(
    sql_path("estimativa_populacional_municipio.sql"),
    con = con
  )
}

#' Ler indicadores municipais observados de matricula
#'
#' Le o snapshot nacional de indicadores municipais observados incluido no
#' pacote. O snapshot e preparado a partir das matriculas e estimativas
#' populacionais municipais e, portanto, nao exige acesso ao MotherDuck em
#' tempo de execucao.
#'
#' @param ufs Siglas de UF opcionais para filtrar os dados.
#' @param municipios Codigos municipais opcionais para filtrar os dados.
#' @param anos Anos opcionais para filtrar os dados.
#'
#' @return Data frame com indicadores observados por municipio.
#' @export
ler_indicadores_matricula_observados_municipio <- function(
  ufs = NULL,
  municipios = NULL,
  anos = NULL
) {
  dados <- read_package_parquet(
    "indicadores_matricula_observados_municipio.parquet"
  )

  if (!is.null(ufs)) {
    dados <- dados[dados$SIGLA_UF %in% as.character(ufs), , drop = FALSE]
  }
  if (!is.null(municipios)) {
    dados <- dados[
      as.character(dados$COD_MUN) %in% as.character(municipios),
      ,
      drop = FALSE
    ]
  }
  if (!is.null(anos)) {
    dados <- dados[dados$ANO %in% as.integer(anos), , drop = FALSE]
  }

  row.names(dados) <- NULL
  dados
}

#' Ler projecao populacional municipal controlada pela UF
#'
#' Por padrao, le o snapshot Parquet instalado com o pacote. Use a fonte
#' MotherDuck apenas para consultar uma versao mais recente da base.
#'
#' @param fonte Fonte dos dados. Use `"pacote"` para ler o snapshot Parquet
#'   instalado com o pacote ou `"motherduck"` para consultar o MotherDuck.
#' @param anos Anos a consultar. Por padrao, de 2025 a 2036.
#' @param ufs Siglas de UF opcionais para filtrar a consulta.
#' @param municipios Codigos municipais opcionais para filtrar a consulta.
#' @param idade_simples Se `TRUE`, retorna idades simples; se `FALSE`, retorna
#'   as faixas escolares agregadas.
#' @param con Conexao opcional com MotherDuck. Se omitida, uma nova conexao
#'   sera aberta e fechada automaticamente.
#'
#' @return Data frame com populacao municipal projetada.
#' @export
ler_projecao_populacional_municipio <- function(
  anos = 2025:2036,
  ufs = NULL,
  municipios = NULL,
  idade_simples = FALSE,
  con = NULL,
  fonte = c("pacote", "motherduck")
) {
  if (!missing(con) && missing(fonte)) {
    fonte <- "motherduck"
  }

  fonte <- match.arg(fonte)

  if (identical(fonte, "pacote")) {
    if (isTRUE(idade_simples)) {
      stop(
        paste(
          "O snapshot do pacote contem a populacao agregada por etapa.",
          "Use `fonte = \"motherduck\"` para consultar idades simples."
        ),
        call. = FALSE
      )
    }

    dados <- read_package_parquet("projecao_populacional_municipio.parquet")
    if (!is.null(anos)) {
      dados <- dados[dados$ANO %in% as.integer(anos), , drop = FALSE]
    }
    if (!is.null(ufs)) {
      dados <- dados[dados$SIGLA %in% as.character(ufs), , drop = FALSE]
    }
    if (!is.null(municipios)) {
      dados <- dados[
        as.character(dados$COD_MUN) %in% as.character(municipios),
        ,
        drop = FALSE
      ]
    }
    dados <- dados[order(dados$COD_MUN, dados$ANO, dados$ETAPA_ENSINO), ]
    row.names(dados) <- NULL
    return(dados)
  }

  if (is.null(con)) {
    con <- motherduck_connect()
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  }

  file <- if (isTRUE(idade_simples)) {
    "projecao_populacional_municipio_idade.sql"
  } else {
    "projecao_populacional_municipio.sql"
  }
  sql <- paste(readLines(sql_path(file), warn = FALSE), collapse = "\n")
  sql <- sub(";[[:space:]]*$", "", sql)

  filtros <- character()
  if (!is.null(anos)) {
    anos <- as.integer(anos)
    if (length(anos) == 0 || anyNA(anos)) {
      stop("`anos` deve conter anos inteiros sem valores ausentes.", call. = FALSE)
    }
    filtros <- c(filtros, sprintf("ANO IN (%s)", paste(unique(anos), collapse = ", ")))
  }
  if (!is.null(ufs)) {
    filtros <- c(
      filtros,
      sprintf(
        "SIGLA IN (%s)",
        paste(DBI::dbQuoteString(con, unique(as.character(ufs))), collapse = ", ")
      )
    )
  }
  if (!is.null(municipios)) {
    filtros <- c(
      filtros,
      sprintf(
        "COD_MUN IN (%s)",
        paste(
          DBI::dbQuoteString(con, unique(as.character(municipios))),
          collapse = ", "
        )
      )
    )
  }

  consulta <- sprintf("SELECT * FROM (%s) AS populacao_municipal", sql)
  if (length(filtros) > 0) {
    consulta <- paste(consulta, "WHERE", paste(filtros, collapse = " AND "))
  }
  ordem <- if (isTRUE(idade_simples)) {
    "ORDER BY COD_MUN, ANO, IDADE"
  } else {
    "ORDER BY COD_MUN, ANO, ETAPA_ENSINO"
  }

  DBI::dbGetQuery(con, paste(consulta, ordem))
}

read_package_parquet <- function(file) {
  path <- package_data_path(file)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  DBI::dbGetQuery(
    con,
    sprintf(
      "SELECT * FROM read_parquet(%s)",
      DBI::dbQuoteString(con, path)
    )
  )
}

package_data_path <- function(file) {
  installed_path <- system.file(
    "extdata",
    file,
    package = "ofertaDemandaDocente"
  )

  if (nzchar(installed_path)) {
    return(installed_path)
  }

  development_path <- file.path("inst", "extdata", file)

  if (file.exists(development_path)) {
    return(development_path)
  }

  stop(
    sprintf(
      paste(
        "Arquivo de dados `%s` nao encontrado.",
        "Gere o snapshot Parquet em `inst/extdata/` antes de instalar o pacote",
        "ou use `fonte = \"motherduck\"`."
      ),
      file
    ),
    call. = FALSE
  )
}

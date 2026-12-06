dir.create("inst/extdata", recursive = TRUE, showWarnings = FALSE)

if (file.exists(".Renviron")) {
  readRenviron(".Renviron")
}

invisible(lapply(list.files("R", pattern = "[.]R$", full.names = TRUE), source))

gerar_dados_parquet <- function() {
  con <- motherduck_connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  write_query_parquet <- function(sql_file, parquet_file) {
    sql <- paste(readLines(sql_file, warn = FALSE), collapse = "\n")
    sql <- sub(";\\s*$", "", sql)
    path <- file.path("inst", "extdata", parquet_file)

    if (file.exists(path)) {
      unlink(path)
    }

    DBI::dbExecute(
      con,
      sprintf(
        "COPY (%s) TO %s (FORMAT PARQUET)",
        sql,
        DBI::dbQuoteString(con, path)
      )
    )

    invisible(path)
  }

  write_data_parquet <- function(data, parquet_file) {
    local_con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
    on.exit(DBI::dbDisconnect(local_con, shutdown = TRUE), add = TRUE)
    duckdb::duckdb_register(local_con, "snapshot", data)
    on.exit(duckdb::duckdb_unregister(local_con, "snapshot"), add = TRUE)

    path <- file.path("inst", "extdata", parquet_file)
    if (file.exists(path)) {
      unlink(path)
    }

    DBI::dbExecute(
      local_con,
      sprintf(
        "COPY snapshot TO %s (FORMAT PARQUET, COMPRESSION ZSTD)",
        DBI::dbQuoteString(local_con, normalizePath(path, mustWork = FALSE))
      )
    )

    invisible(path)
  }

  write_query_parquet(
    "sql/matricula_faixaetaria.sql",
    "matricula_faixaetaria.parquet"
  )

  write_query_parquet(
    "sql/matricula_faixaetaria_etapa.sql",
    "matricula_faixaetaria_etapa.parquet"
  )

  matriculas_rede <- ler_matriculas_rede_municipio_2025(
    fonte = "motherduck",
    con = con
  )
  write_data_parquet(
    matriculas_rede,
    "matriculas_rede_municipio_2025.parquet"
  )

  write_query_parquet(
    "sql/projecao_populacional.sql",
    "projecao_populacional_ibge.parquet"
  )

  matriculas_municipio <- motherduck_read_sql(
    sql_path("matricula_municipio_faixaetaria.sql"),
    con = con
  )
  matriculas_municipio_etapa <- motherduck_read_sql(
    sql_path("matricula_municipio_faixaetaria_etapa.sql"),
    con = con
  )
  populacao_municipio <- motherduck_read_sql(
    sql_path("estimativa_populacional_municipio.sql"),
    con = con
  )

  # Renomeacoes municipais ao longo da serie nao devem criar mais de um nome
  # para o mesmo codigo IBGE no calculo dos indicadores.
  nomes_recentes <- matriculas_municipio_etapa[
    order(matriculas_municipio_etapa$COD_MUN, -matriculas_municipio_etapa$ANO),
    c("COD_MUN", "NO_MUNICIPIO")
  ]
  nomes_recentes <- nomes_recentes[!duplicated(nomes_recentes$COD_MUN), ]
  matriculas_municipio_etapa$NO_MUNICIPIO <- nomes_recentes$NO_MUNICIPIO[
    match(matriculas_municipio_etapa$COD_MUN, nomes_recentes$COD_MUN)
  ]
  matriculas_municipio$NO_MUNICIPIO <- nomes_recentes$NO_MUNICIPIO[
    match(matriculas_municipio$COD_MUN, nomes_recentes$COD_MUN)
  ]

  # Mantem as combinacoes sem matriculas no snapshot. O menor double positivo
  # evita uma divisao por zero sem alterar os demais componentes das taxas.
  totais_zerados <- matriculas_municipio_etapa$FAIXA_ETARIA == "Total" &
    matriculas_municipio_etapa$QT_MAT == 0
  matriculas_municipio_etapa$QT_MAT[totais_zerados] <- .Machine$double.eps

  indicadores_municipio <-
    calcular_indicadores_matricula_observados_municipio(
      matriculas = matriculas_municipio_etapa,
      populacao = populacao_municipio,
      anos = 2016:2025,
      matriculas_faixaetaria = matriculas_municipio
    )
  write_data_parquet(
    indicadores_municipio,
    "indicadores_matricula_observados_municipio.parquet"
  )

  write_query_parquet(
    "sql/projecao_populacional_municipio.sql",
    "projecao_populacional_municipio.parquet"
  )
}

gerar_dados_parquet()

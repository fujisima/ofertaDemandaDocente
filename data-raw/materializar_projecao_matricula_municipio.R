if (file.exists(".Renviron")) {
  readRenviron(".Renviron")
}

source("R/motherduck.R")

materializar_projecao_matricula_municipio <- function() {
projecao <- targets::tar_read(matriculas_etapa_projetadas_municipio)

colunas_obrigatorias <- c(
  "ANO",
  "SIGLA_UF",
  "COD_MUN",
  "NO_MUNICIPIO",
  "ETAPA_ENSINO",
  "ETAPA_ENSINO_NOME",
  "MATRICULAS_PRELIMINARES",
  "TOTAL_PRELIMINAR_UF",
  "TOTAL_CONTROLE_UF",
  "FATOR_AJUSTE_UF",
  "DESVIO_RELATIVO_UF",
  "TOTAL_MATRICULAS",
  "METODO_AJUSTE",
  "TIPO_DADO"
)

colunas_ausentes <- setdiff(colunas_obrigatorias, names(projecao))
if (length(colunas_ausentes) > 0) {
  stop(
    sprintf(
      "A projecao nao contem as colunas: %s.",
      paste(colunas_ausentes, collapse = ", ")
    ),
    call. = FALSE
  )
}

if (anyNA(projecao[, colunas_obrigatorias])) {
  stop("A projecao municipal contem valores ausentes.", call. = FALSE)
}

colunas_numericas <- c(
  "MATRICULAS_PRELIMINARES",
  "TOTAL_PRELIMINAR_UF",
  "TOTAL_CONTROLE_UF",
  "FATOR_AJUSTE_UF",
  "DESVIO_RELATIVO_UF",
  "TOTAL_MATRICULAS"
)
if (any(!is.finite(as.matrix(projecao[, colunas_numericas])))) {
  stop("A projecao municipal contem valores numericos nao finitos.", call. = FALSE)
}

colunas_nao_negativas <- setdiff(
  colunas_numericas,
  "DESVIO_RELATIVO_UF"
)
if (any(projecao[, colunas_nao_negativas] < 0)) {
  stop("A projecao municipal contem valores negativos.", call. = FALSE)
}

chaves <- c("ANO", "SIGLA_UF", "COD_MUN", "ETAPA_ENSINO")
chave <- do.call(paste, c(projecao[chaves], sep = "\r"))
if (anyDuplicated(chave)) {
  stop("A projecao municipal contem chaves duplicadas.", call. = FALSE)
}

chaves_controle <- c("ANO", "SIGLA_UF", "ETAPA_ENSINO")
totais <- aggregate(
  projecao$TOTAL_MATRICULAS,
  by = projecao[chaves_controle],
  FUN = sum
)
names(totais)[names(totais) == "x"] <- "TOTAL_MUNICIPIOS"

controles <- unique(
  projecao[, c(chaves_controle, "TOTAL_CONTROLE_UF")]
)
if (anyDuplicated(do.call(paste, c(controles[chaves_controle], sep = "\r")))) {
  stop("Ha mais de um total de controle por UF, etapa e ano.", call. = FALSE)
}

fechamento <- merge(totais, controles, by = chaves_controle, all = TRUE)
diferenca <- abs(
  fechamento$TOTAL_MUNICIPIOS - fechamento$TOTAL_CONTROLE_UF
)
limite <- 1e-8 * pmax(1, abs(fechamento$TOTAL_CONTROLE_UF))
if (anyNA(fechamento) || any(diferenca > limite)) {
  stop("A projecao municipal nao fecha nos totais de controle das UFs.", call. = FALSE)
}

con <- motherduck_connect()
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

duckdb::duckdb_register(con, "projecao_municipio_local", projecao)
on.exit(
  duckdb::duckdb_unregister(con, "projecao_municipio_local"),
  add = TRUE
)

DBI::dbExecute(
  con,
  paste(
    "CREATE OR REPLACE TABLE",
    "fujisima_db.marts.tb_projecao_matricula_municipio AS",
    "SELECT",
    "CAST(ANO AS INTEGER) AS ANO,",
    "CAST(SIGLA_UF AS VARCHAR) AS SIGLA_UF,",
    "CAST(COD_MUN AS VARCHAR) AS COD_MUN,",
    "CAST(NO_MUNICIPIO AS VARCHAR) AS NO_MUNICIPIO,",
    "CAST(ETAPA_ENSINO AS VARCHAR) AS ETAPA_ENSINO,",
    "CAST(ETAPA_ENSINO_NOME AS VARCHAR) AS ETAPA_ENSINO_NOME,",
    "CAST(MATRICULAS_PRELIMINARES AS DOUBLE) AS MATRICULAS_PRELIMINARES,",
    "CAST(TOTAL_PRELIMINAR_UF AS DOUBLE) AS TOTAL_PRELIMINAR_UF,",
    "CAST(TOTAL_CONTROLE_UF AS DOUBLE) AS TOTAL_CONTROLE_UF,",
    "CAST(FATOR_AJUSTE_UF AS DOUBLE) AS FATOR_AJUSTE_UF,",
    "CAST(DESVIO_RELATIVO_UF AS DOUBLE) AS DESVIO_RELATIVO_UF,",
    "CAST(TOTAL_MATRICULAS AS DOUBLE) AS TOTAL_MATRICULAS,",
    "CAST(METODO_AJUSTE AS VARCHAR) AS METODO_AJUSTE,",
    "CAST(TIPO_DADO AS VARCHAR) AS TIPO_DADO,",
    "CURRENT_TIMESTAMP AS MATERIALIZADO_EM",
    "FROM projecao_municipio_local"
  )
)

contagem_materializada <- DBI::dbGetQuery(
  con,
  paste(
    "SELECT COUNT(*) AS N",
    "FROM fujisima_db.marts.tb_projecao_matricula_municipio"
  )
)
linhas_materializadas <- as.numeric(contagem_materializada$N[[1]])

if (linhas_materializadas != nrow(projecao)) {
  stop(
    "A quantidade de linhas materializadas difere da projecao local.",
    call. = FALSE
  )
}

message(
  sprintf(
    "Materializadas %s linhas em fujisima_db.marts.tb_projecao_matricula_municipio.",
    linhas_materializadas
  )
)
}

materializar_projecao_matricula_municipio()

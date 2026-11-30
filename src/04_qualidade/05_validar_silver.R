validar_silver <-
function(
    caminho,
    identificacao = "BASE EM VERIFICACAO"
) {

  for (pacote in c("DBI", "duckdb")) {
    if (!requireNamespace(pacote, quietly = TRUE)) {
      stop("Pacote ausente: ", pacote)
    }
  }

  if (!file.exists(caminho)) {
    stop("Banco nao encontrado: ", caminho)
  }

  con <- DBI::dbConnect(
    duckdb::duckdb(),
    dbdir = caminho,
    read_only = TRUE
  )

  on.exit(DBI::dbDisconnect(con), add = TRUE)

  tabelas <- DBI::dbListTables(con)

  if (!"silver_hemodinamica" %in% tabelas) {
    stop("Tabela Silver ausente.")
  }

  colunas <- DBI::dbListFields(
    con,
    "silver_hemodinamica"
  )

  obrigatorias <- c("Sequência interna")
  ausentes <- setdiff(obrigatorias, colunas)

  if (length(ausentes) > 0) {
    stop(
      "Colunas ausentes: ",
      paste(ausentes, collapse = ", ")
    )
  }

  indicadores <- DBI::dbGetQuery(
    con,
    "
    SELECT
      COUNT(*) AS registros,

      COUNT(DISTINCT \"Sequência interna\")
        AS sequencias_distintas,

      COUNT(*) FILTER (
        WHERE \"Sequência interna\" IS NULL
        OR TRIM(CAST(\"Sequência interna\" AS VARCHAR)) = ''
      ) AS sequencias_vazias

    FROM silver_hemodinamica
    "
  )

  if (indicadores$registros == 0) {
    stop("Silver vazia.")
  }

  if (
    indicadores$sequencias_vazias > 0
  ) {
    stop("FALHA: existem chaves vazias.")
  }

  if (
    indicadores$registros != indicadores$sequencias_distintas
  ) {
    stop("FALHA: existem chaves duplicadas.")
  }

  cat("\nVALIDACAO DA SILVER\n\n")
  cat("Identificacao:", identificacao, "\n")
  cat("Banco:", basename(caminho), "\n")
  cat("Total de tabelas:", length(tabelas), "\n")

  cat("\nINTEGRIDADE\n")
  cat("Registros:", indicadores$registros, "\n")
  cat("Sequencias distintas:", indicadores$sequencias_distintas, "\n")
  cat("Sequencias vazias:", indicadores$sequencias_vazias, "\n")

  cat("\nRESULTADO: INTEGRIDADE BASICA OK\n")

  invisible(indicadores)
}

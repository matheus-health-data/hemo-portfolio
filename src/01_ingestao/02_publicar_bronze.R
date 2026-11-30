publicar_bronze <-
function(
    caminho_txt,
    simular = TRUE
) {

  # 1. Verificar dependencias

  for (pacote in c("DBI", "duckdb")) {
    if (!requireNamespace(pacote, quietly = TRUE)) {
      stop("Pacote ausente: ", pacote)
    }
  }

  # 2. Localizar o importador

  script_importador <- "src/01_ingestao/01_importar_tasy.R"

  if (!file.exists(script_importador)) {
    stop("Importador Tasy nao encontrado.")
  }

  ambiente <- new.env(parent = baseenv())

  source(
    script_importador,
    local = ambiente,
    encoding = "UTF-8"
  )

  # 3. Importar o arquivo

  resultado <- ambiente$importar_tasy(caminho_txt)

  dados <- resultado$dados
  mapa <- resultado$mapa_colunas
  auditoria <- resultado$auditoria

  # 4. Conferir a integridade da importacao

  if (
    nrow(dados) == 0L ||
    nrow(mapa) != ncol(dados) ||
    anyDuplicated(names(dados))
  ) {
    stop("Falha estrutural na importacao.")
  }

  chaves <- trimws(
    as.character(dados[["Sequência interna"]])
  )

  if (
    anyNA(chaves) ||
    any(!nzchar(chaves)) ||
    anyDuplicated(chaves)
  ) {
    stop("Chaves invalidas na Bronze.")
  }

  # 5. Identificar a extracao

  hash <- unname(tools::md5sum(caminho_txt))

  if (
    is.na(hash) ||
    !nzchar(hash) ||
    !identical(
      as.character(auditoria$md5_arquivo),
      as.character(hash)
    )
  ) {
    stop("O arquivo mudou durante a importacao.")
  }

  # 6. Definir o destino local

  ambiente_config <- new.env(parent = baseenv())

  sys.source(
    "src/00_ambiente/config.R",
    envir = ambiente_config
  )

  caminhos <- ambiente_config$caminhos_projeto()

  pasta <- caminhos$seguro

  destino <- ambiente_config$caminho_bronze(caminhos, hash)

  # 7. Apresentar o diagnostico

  cat("\nDIAGNOSTICO DA BRONZE\n\n")

  cat("Arquivo:", basename(caminho_txt), "\n")
  cat("Registros:", nrow(dados), "\n")
  cat("Colunas originais:", ncol(dados), "\n")
  cat("Colunas mapeadas:", nrow(mapa), "\n")
  cat("Nomes repetidos:", auditoria$nomes_repetidos, "\n")

  cat(
    "Extracao ja publicada:",
    file.exists(destino),
    "\n"
  )

  # 8. Simulacao: nao gravar arquivos

  if (isTRUE(simular)) {
    cat("\nMODO SIMULACAO\n")
    cat("Nenhum banco foi criado ou alterado.\n")

    return(invisible(auditoria))
  }

  # 9. Impedir sobrescritas

  if (file.exists(destino)) {
    stop("Esta extracao ja possui uma Bronze publicada.")
  }

  dir.create(
    pasta,
    recursive = TRUE,
    showWarnings = FALSE
  )

  temporario <- file.path(
    pasta,
    paste0(".bronze_", hash, "_", Sys.getpid(), ".duckdb")
  )

  if (file.exists(temporario)) {
    stop("Arquivo temporario ja existe.")
  }

  # 10. Acrescentar metadados sem alterar valores originais

  campos_reservados <- c(
    "bronze_id_extracao",
    "bronze_ordem_registro"
  )

  if (any(campos_reservados %in% names(dados))) {
    stop("Conflito com campos reservados da Bronze.")
  }

  dados$bronze_id_extracao <- rep(hash, nrow(dados))
  dados$bronze_ordem_registro <- seq_len(nrow(dados))

  auditoria$data_ingestao_utc <- format(
    Sys.time(),
    "%Y-%m-%d %H:%M:%S",
    tz = "UTC"
  )

  # 11. Controles de qualidade

  controles <- data.frame(
    id_extracao = hash,
    registros = nrow(dados),
    colunas_origem = nrow(mapa),
    chaves_vazias = sum(is.na(chaves) | !nzchar(chaves)),
    chaves_duplicadas = sum(duplicated(chaves)),
    nomes_repetidos = auditoria$nomes_repetidos,
    situacao = "APROVADO_ESTRUTURALMENTE"
  )

  # 12. Criar banco temporario

  conexao <- NULL
  transacao <- FALSE
  publicado <- FALSE

  on.exit({

    if (!is.null(conexao)) {
      if (transacao) {
        try(DBI::dbRollback(conexao), silent = TRUE)
      }

      try(
        DBI::dbDisconnect(conexao, shutdown = TRUE),
        silent = TRUE
      )
    }

    if (!publicado) {
      unlink(temporario)
      unlink(paste0(temporario, ".wal"))
    }

  }, add = TRUE)

  conexao <- DBI::dbConnect(
    duckdb::duckdb(),
    dbdir = temporario
  )

  DBI::dbBegin(conexao)
  transacao <- TRUE

  # 13. Gravar as quatro tabelas

  DBI::dbWriteTable(
    conexao,
    "bronze_hemodinamica",
    dados
  )

  DBI::dbWriteTable(
    conexao,
    "bronze_extracoes",
    auditoria
  )

  DBI::dbWriteTable(
    conexao,
    "bronze_mapeamento_colunas",
    mapa
  )

  DBI::dbWriteTable(
    conexao,
    "bronze_controles_qualidade",
    controles
  )

  # 14. Conferir a gravacao

  conferidos <- DBI::dbGetQuery(
    conexao,
    "SELECT COUNT(*) AS total FROM bronze_hemodinamica"
  )$total

  if (conferidos != nrow(dados)) {
    stop("Falha na conferencia dos registros gravados.")
  }

  DBI::dbCommit(conexao)
  transacao <- FALSE

  DBI::dbDisconnect(conexao, shutdown = TRUE)
  conexao <- NULL

  # 15. Publicar somente apos concluir as verificacoes

  if (file.exists(destino)) {
    stop("Destino criado por outro processo. Publicacao interrompida.")
  }

  if (!file.rename(temporario, destino)) {
    stop("Falha ao publicar a Bronze.")
  }

  publicado <- TRUE

  cat("\nBRONZE PUBLICADA COM SUCESSO\n")
  cat("Registros:", conferidos, "\n")
  cat("Tabelas: 4\n")

  invisible(auditoria)
}

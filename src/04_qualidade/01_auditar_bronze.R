auditar_bronze <-
function() {

  ambiente_config <- new.env(parent = baseenv())

  sys.source(
    "src/00_ambiente/config.R",
    envir = ambiente_config
  )

  caminhos <- ambiente_config$caminhos_projeto()

  arquivo_txt <- caminhos$arquivo_export

  stopifnot(
    file.exists(arquivo_txt),
    requireNamespace("DBI", quietly = TRUE),
    requireNamespace("duckdb", quietly = TRUE)
  )

  # Carregar o importador existente
  ambiente <- new.env(parent = baseenv())

  sys.source(
    "src/01_ingestao/01_importar_tasy.R",
    envir = ambiente
  )

  origem <- ambiente$importar_tasy(arquivo_txt)

  hash <- unname(tools::md5sum(arquivo_txt))

  banco <- ambiente_config$caminho_bronze(caminhos, hash)

  stopifnot(file.exists(banco))

  # Abrir Bronze em modo somente leitura
  con <- DBI::dbConnect(
    duckdb::duckdb(),
    dbdir = banco,
    read_only = TRUE
  )

  on.exit(DBI::dbDisconnect(con), add = TRUE)

  tabelas <- c(
    "bronze_hemodinamica",
    "bronze_extracoes",
    "bronze_mapeamento_colunas",
    "bronze_controles_qualidade"
  )

  tabelas_ok <- all(
    tabelas %in% DBI::dbListTables(con)
  )

  if (!tabelas_ok) {
    stop("Existem tabelas ausentes na Bronze.")
  }

  # Comparar Bronze com TXT
  bronze <- DBI::dbGetQuery(
    con,
    'SELECT * FROM bronze_hemodinamica
     ORDER BY bronze_ordem_registro'
  )

  names(bronze) <- DBI::dbListFields(
    con,
    "bronze_hemodinamica"
  )

  esperado <- c(
    names(origem$dados),
    "bronze_id_extracao",
    "bronze_ordem_registro"
  )

  stopifnot(
    nrow(bronze) == nrow(origem$dados),
    identical(names(bronze), esperado)
  )

  iguais <- vapply(
    seq_len(ncol(origem$dados)),
    function(i) {
      identical(
        as.character(bronze[[i]]),
        as.character(origem$dados[[i]])
      )
    },
    logical(1)
  )

  # Verificar mapeamento
  mapa <- DBI::dbReadTable(
    con,
    "bronze_mapeamento_colunas"
  )

  referencia <- origem$mapa_colunas

  mapa_ok <- identical(
    as.character(mapa$nome_original),
    as.character(referencia$nome_original)
  ) &&
    identical(
      as.character(mapa$nome_tecnico),
      as.character(referencia$nome_tecnico)
    ) &&
    identical(
      as.integer(mapa$posicao),
      as.integer(referencia$posicao)
    )

  # Verificar metadados
  extracoes <- DBI::dbReadTable(
    con,
    "bronze_extracoes"
  )

  controles <- DBI::dbReadTable(
    con,
    "bronze_controles_qualidade"
  )

  metadados_ok <- (
    nrow(extracoes) == 1L &&
    nrow(controles) == 1L &&
    as.character(extracoes$md5_arquivo[1]) == hash &&
    as.integer(extracoes$registros[1]) == nrow(bronze) &&
    as.integer(extracoes$colunas[1]) == ncol(origem$dados) &&
    as.character(controles$id_extracao[1]) == hash
  )

  ordem_ok <- identical(
    as.integer(bronze$bronze_ordem_registro),
    seq_len(nrow(bronze))
  )

  aprovado <- isTRUE(
    all(iguais) &&
    mapa_ok &&
    metadados_ok &&
    ordem_ok
  )

  cat("\nAUDITORIA DA BRONZE\n\n")
  cat("Tabelas verificadas:", length(tabelas), "\n")
  cat("Registros:", nrow(bronze), "\n")
  cat("Colunas originais:", ncol(origem$dados), "\n")
  cat("Colunas identicas ao TXT:", sum(iguais), "\n")
  cat("Mapeamento preservado:", mapa_ok, "\n")
  cat("Metadados consistentes:", metadados_ok, "\n")
  cat("Ordem preservada:", ordem_ok, "\n")

  cat(
    "\nRESULTADO:",
    if (aprovado) "BRONZE AUDITADA" else "REVISAR",
    "\n"
  )

  if (!aprovado) {
    stop("Auditoria encontrou divergencias.")
  }

  invisible(TRUE)
}

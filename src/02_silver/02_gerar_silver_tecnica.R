gerar_silver_tecnica <-
function(banco_bronze) {

  stopifnot(
    file.exists(banco_bronze),
    requireNamespace("DBI", quietly = TRUE),
    requireNamespace("duckdb", quietly = TRUE)
  )

  con <- DBI::dbConnect(
    duckdb::duckdb(),
    dbdir = banco_bronze,
    read_only = TRUE
  )

  on.exit(DBI::dbDisconnect(con), add = TRUE)

  # Ler registros originais

  bronze <- DBI::dbReadTable(
    con, "bronze_hemodinamica"
  )

  names(bronze) <- DBI::dbListFields(
    con, "bronze_hemodinamica"
  )

  mapa <- DBI::dbReadTable(
    con, "bronze_mapeamento_colunas"
  )

  mapa <- mapa[
    order(as.integer(mapa$posicao)),
    ,
    drop = FALSE
  ]

  # Selecionar os 94 campos do contrato, pelo nome e na ordem
  # historica (01_contrato_campos_tasy.R). Campos excluidos por
  # privacidade sao descartados; qualquer outro desvio interrompe.

  presentes <- as.character(mapa$nome_tecnico)

  campos <- campos_tasy_contrato()

  excluidos <- intersect(presentes, campos_tasy_excluidos())

  restantes <- setdiff(presentes, excluidos)

  novos <- setdiff(restantes, campos)
  ausentes <- setdiff(campos, restantes)

  if (length(novos) > 0L || length(ausentes) > 0L) {
    stop(
      "Export fora do contrato de campos. Novos: ",
      paste(novos, collapse = ", "),
      " | Ausentes: ",
      paste(ausentes, collapse = ", "),
      call. = FALSE
    )
  }

  stopifnot(
    length(campos) == 94L,
    anyDuplicated(campos) == 0L,
    anyDuplicated(presentes) == 0L,
    all(campos %in% names(bronze))
  )

  silver <- bronze[
    ,
    campos,
    drop = FALSE
  ]

  # Renomeamentos de campos homonimos, comprovados por auditoria

  origem <- c(
    "Classificação da agenda",
    "Nome usuário original",
    "Nome usuário original__dup1",
    "Classificação da agenda__dup1"
  )

  destino <- c(
    "classificacao_agenda_codigo",
    "nome_usuario_original_pos24",
    "nome_usuario_original_pos58",
    "classificacao_agenda_descricao"
  )

  stopifnot(all(origem %in% names(silver)))

  names(silver)[
    match(origem, names(silver))
  ] <- destino

  stopifnot(anyDuplicated(names(silver)) == 0L)

  # Padronizar datas no formato historico dos exports TXT

  silver[] <- lapply(silver, padronizar_datas_tasy)

  # Validar chave

  chave <- as.character(
    silver[["Sequência interna"]]
  )

  stopifnot(
    !anyNA(chave),
    all(nzchar(trimws(chave))),
    anyDuplicated(chave) == 0L
  )

  silver
}

# Formato canonico de datas (o dos exports TXT do Tasy):
# - data: dd/mm/aaaa
# - data e hora: dd/mm/aaaa hh:mm
# O export CSV (UTF-16) traz aaaa-mm-dd e segundos (hh:mm:ss); somente
# valores que casam exatamente com esses padroes sao convertidos.
# Os segundos sao descartados (os exports TXT nao os possuem).

padronizar_datas_tasy <- function(x) {

  if (!is.character(x)) {
    return(x)
  }

  v <- trimws(x)

  iso_data <- !is.na(v) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", v)
  iso_hora <- !is.na(v) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}(:[0-9]{2})?$", v)
  br_segundos <- !is.na(v) & grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4} [0-9]{2}:[0-9]{2}:[0-9]{2}$", v)

  data_br <- function(s) {
    paste0(substr(s, 9L, 10L), "/", substr(s, 6L, 7L), "/", substr(s, 1L, 4L))
  }

  x[iso_data] <- data_br(v[iso_data])
  x[iso_hora] <- paste(data_br(v[iso_hora]), substr(v[iso_hora], 12L, 16L))
  x[br_segundos] <- substr(v[br_segundos], 1L, 16L)

  x
}

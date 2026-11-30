# Formatos de export do Tasy reconhecidos:
# - TXT: UTF-8, separado por tabulacao (exports de 2026-10-03 e 2026-10-29);
# - CSV: UTF-16LE, separado por ponto e virgula (export de 2026-11-10).
# O conteudo e lido como texto, sem conversao de valores.

detectar_formato_tasy <- function(caminho) {

  inicio <- readBin(caminho, what = "raw", n = 4096L)

  if (length(inicio) < 2L) {
    stop("Arquivo vazio ou ilegivel.")
  }

  utf16 <- (inicio[1] == as.raw(0xFF) && inicio[2] == as.raw(0xFE)) ||
    (length(inicio) >= 4L && inicio[2] == as.raw(0x00) && inicio[4] == as.raw(0x00))

  codificacao <- if (utf16) "UTF-16LE" else "UTF-8"

  # Contar separadores nos bytes da primeira linha (sem decodificar texto)
  primeira_linha <- inicio[seq_len(match(as.raw(0x0A), inicio, nomatch = length(inicio)))]

  tabs <- sum(primeira_linha == as.raw(0x09))
  pvs <- sum(primeira_linha == as.raw(0x3B))

  if (tabs == 0L && pvs == 0L) {
    stop("Separador do export nao reconhecido.")
  }

  separador <- if (tabs >= pvs) "\t" else ";"

  list(
    codificacao = codificacao,
    separador = separador,
    nome = paste0(
      if (codificacao == "UTF-16LE") "UTF16LE" else "UTF8",
      "_",
      if (separador == "\t") "TAB" else "PONTO_E_VIRGULA"
    )
  )
}

importar_tasy <-
function(caminho_txt) {

  if (!file.exists(caminho_txt)) {
    stop("Arquivo do export nao encontrado.")
  }

  formato <- detectar_formato_tasy(caminho_txt)

  # Importacao respeitando campos entre aspas
  dados <- utils::read.delim(
    caminho_txt,
    header = TRUE,
    sep = formato$separador,
    quote = "\"",
    check.names = FALSE,
    stringsAsFactors = FALSE,
    colClasses = "character",
    comment.char = "",
    fill = FALSE,
    row.names = NULL,
    fileEncoding = formato$codificacao
  )

  if (nrow(dados) == 0L) {
    stop("Arquivo sem registros.")
  }

  # Remover marca de ordem de bytes (BOM) do primeiro cabecalho
  names(dados)[1L] <- sub("^﻿", "", names(dados)[1L])

  # Preservar os nomes originais para auditoria
  nomes_originais <- names(dados)

  # Identificar cabeçalhos vazios
  nomes_tratados <- nomes_originais

  vazios <- is.na(nomes_tratados) |
    trimws(nomes_tratados) == ""

  nomes_tratados[vazios] <- sprintf(
    "coluna_sem_nome_%03d",
    which(vazios)
  )

  # Criar nomes tecnicos unicos
  nomes_tecnicos <- make.unique(
    nomes_tratados,
    sep = "__dup"
  )

  # Mapeamento de rastreabilidade
  mapa_colunas <- data.frame(
    posicao = seq_along(nomes_originais),
    nome_original = nomes_originais,
    nome_tecnico = nomes_tecnicos,
    stringsAsFactors = FALSE
  )

  names(dados) <- nomes_tecnicos

  # Validar coluna de identificacao
  if (sum(nomes_originais == "Sequência interna") != 1L) {
    stop("Sequência interna ausente ou repetida.")
  }

  chaves <- trimws(
    as.character(dados[["Sequência interna"]])
  )

  if (
    anyNA(chaves) ||
    any(chaves == "") ||
    anyDuplicated(chaves)
  ) {
    stop("Sequencias internas vazias ou duplicadas.")
  }

  # Metadados da importacao
  auditoria <- data.frame(
    arquivo = basename(caminho_txt),
    registros = nrow(dados),
    colunas = ncol(dados),
    nomes_repetidos = length(
      unique(nomes_originais[duplicated(nomes_originais)])
    ),
    tamanho_bytes = file.info(caminho_txt)$size,
    formato = formato$nome,
    md5_arquivo = unname(tools::md5sum(caminho_txt))
  )

  # Retornar dados e auditoria separadamente
  list(
    dados = dados,
    mapa_colunas = mapa_colunas,
    auditoria = auditoria
  )
}

normalizar_chave_v2 <-
function(x) {
  y <- as.character(x)
  y[is.na(y)] <- ""
  y <- enc2utf8(y)
  y <- gsub("\u00A0", " ", y, fixed = TRUE)
  y <- trimws(gsub("[[:space:]]+", " ", y))
  y <- tolower(y)
  y <- suppressWarnings(iconv(y, from = "UTF-8", to = "ASCII//TRANSLIT", sub = ""))
  y
}
padronizar_convenios <-
function(dados, mapa) {

  stopifnot(
    is.data.frame(dados),
    is.data.frame(mapa),
    all(c("Convênio", "Sequência interna") %in% names(dados)),
    all(c("de", "para") %in% names(mapa)),
    !any(c(
      "convenio_nome_padronizado",
      "status_convenio_padronizado"
    ) %in% names(dados))
  )

  # Utilizar a normalizacao ORIGINAL
  chaves_mapa <- normalizar_chave_v2(mapa[["de"]])
  chaves_dados <- normalizar_chave_v2(dados[["Convênio"]])

  destinos <- as.character(mapa[["para"]])

  # Validar integridade do de-para
  stopifnot(
    !anyNA(chaves_mapa),
    !anyNA(chaves_dados),
    anyDuplicated(chaves_mapa) == 0L,
    !anyNA(destinos),
    all(nzchar(trimws(destinos)))
  )

  # Associacao exata apos normalizacao
  posicao <- match(chaves_dados, chaves_mapa)

  if (anyNA(posicao)) {
    stop(
      paste(
        "Existem",
        sum(is.na(posicao)),
        "registros com convenio nao mapeado."
      )
    )
  }

  # Preservar os dados originais
  resultado <- dados

  resultado$convenio_nome_padronizado <-
    destinos[posicao]

  resultado$status_convenio_padronizado <- ifelse(
    chaves_dados == "",
    "VERIFICAR_ATENDIMENTO",
    "MAPEADO_DEPARA_GESTAO"
  )

  resultado
}

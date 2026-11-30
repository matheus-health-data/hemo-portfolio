
# EXPECTATIVAS DE QUALIDADE DE DADOS
#
# Separa as regras de transformacao (scripts 02 a 15) das contagens
# esperadas de uma extracao especifica (fotografia).
#
# - expectativas = NULL: somente regras e contratos de esquema.
# - expectativas = lista: tambem confere as contagens por etapa.
#
# Formato: list(<etapa> = list(<indicador> = <valor inteiro>, ...)).
# Indicador previsto e nao observado, ou valor divergente, interrompe.

conferir_expectativas <- function(etapa, observado, expectativas = NULL) {

  if (is.null(expectativas)) {
    return(invisible(TRUE))
  }

  esperado <- expectativas[[etapa]]

  if (is.null(esperado)) {
    return(invisible(TRUE))
  }

  faltantes <- setdiff(names(esperado), names(observado))

  if (length(faltantes) > 0L) {
    stop(
      "Expectativa sem indicador observado em ", etapa, ": ",
      paste(faltantes, collapse = ", "),
      call. = FALSE
    )
  }

  divergentes <- names(esperado)[vapply(
    names(esperado),
    function(k) !identical(as.integer(observado[[k]]), as.integer(esperado[[k]])),
    logical(1)
  )]

  if (length(divergentes) > 0L) {
    detalhe <- vapply(
      divergentes,
      function(k) paste0(k, " = ", observado[[k]], " (esperado ", esperado[[k]], ")"),
      character(1)
    )
    stop(
      "Expectativa divergente em ", etapa, ": ",
      paste(detalhe, collapse = "; "),
      call. = FALSE
    )
  }

  invisible(TRUE)
}

# INTEGRIDADE DE REFERENCIAS CONTROLADAS
#
# Cada referencia controlada (de-para, ajustes, excecoes) tem um arquivo
# irmao <arquivo>.sha256 com o hash aprovado. Alterar a referencia sem
# atualizar (e revisar) o hash aprovado interrompe o pipeline.

sha_aprovado <- function(arquivo) {

  irmao <- paste0(arquivo, ".sha256")

  if (!file.exists(irmao)) {
    stop("Hash aprovado ausente para ", basename(arquivo), call. = FALSE)
  }

  valor <- trimws(readLines(irmao, n = 1L, warn = FALSE))

  if (!grepl("^[0-9a-f]{64}$", valor)) {
    stop("Hash aprovado invalido para ", basename(arquivo), call. = FALSE)
  }

  valor
}


# VALIDACAO DE BUNDLE FHIR R4 COM O VALIDADOR OFICIAL HL7
#
# Usa o JDK e o validator_cli.jar da pasta segura (config.R).
# Ambiente interno: sem servidor de terminologia (-tx n/a). Por padrao
# carrega o guia da ANS (caminhos$pacote_fhir_ans), cujos CodeSystems
# CBHPM e TUSS-23 sao completos: codigos e descricoes sao conferidos.
# Com igs = NULL valida somente contra o FHIR R4 base.
#
# Retorna contagem de mensagens por severidade e as mensagens de erro.

validar_bundle_fhir <- function(
  arquivo,
  caminhos,
  saida = NULL,
  igs = caminhos$pacote_fhir_ans
) {

  if (!file.exists(arquivo)) stop("Bundle nao encontrado.", call. = FALSE)

  # Pacote da ANS: valida codigos e descricoes CBHPM e TUSS-23
  if (length(igs) > 0L && !all(file.exists(igs))) {
    stop("Pacote FHIR informado nao encontrado: ", paste(igs[!file.exists(igs)], collapse = ", "), call. = FALSE)
  }
  if (!file.exists(caminhos$java)) stop("Java nao encontrado.", call. = FALSE)
  if (!file.exists(caminhos$validador_fhir)) stop("Validador FHIR nao encontrado.", call. = FALSE)

  if (is.null(saida)) saida <- sub("\\.json$", "_validacao.json", arquivo)

  log <- system2(
    caminhos$java,
    c("-jar", shQuote(caminhos$validador_fhir), shQuote(arquivo),
      "-version", "4.0.1", "-tx", "n/a", "-output", shQuote(saida),
      if (length(igs) > 0L) as.vector(rbind("-ig", igs)) else character()),
    stdout = TRUE, stderr = TRUE
  )

  if (!file.exists(saida)) {
    stop("Validador nao gerou resultado. Ultimas linhas: ",
         paste(utils::tail(log, 5), collapse = " | "), call. = FALSE)
  }

  resultado <- jsonlite::fromJSON(saida, simplifyVector = FALSE)

  problemas <- if (identical(resultado$resourceType, "OperationOutcome")) {
    resultado$issue
  } else {
    unlist(lapply(resultado$entry, function(e) e$resource$issue), recursive = FALSE)
  }

  severidade <- vapply(problemas, function(p) p$severity, character(1))
  texto <- vapply(problemas, function(p) {
    paste0(if (is.null(p$expression)) "" else paste0(p$expression[[1]], ": "),
           if (is.null(p$details$text)) "" else p$details$text)
  }, character(1))

  invisible(list(
    contagem = table(factor(severidade, levels = c("fatal", "error", "warning", "information"))),
    erros = texto[severidade %in% c("fatal", "error")],
    avisos = texto[severidade == "warning"],
    arquivo_resultado = saida
  ))
}


# CLASSIFICACAO DO STATUS DE HOMOLOGACAO TUSS
#
# Reconstroi o campo historico:
# status_homologacao_tuss
#
# Regra:
# - Codigo TUSS final valido:
#   CODIGO_TUSS22_ASSOCIADO
#
# - Sem codigo TUSS final em bloqueio de agenda:
#   MARCADOR_HIFEN_SEM_CODIGO
#
# - Sem codigo TUSS final fora de bloqueio:
#   SEM_CODIGO_PENDENTE_REVISAO
#   (nao ocorre na fotografia de referencia)
#
# A nomenclatura do campo pertence ao esquema historico.
# Nao representa comprovacao de homologacao formal.
#
# Nao consulta a Silver historica.
# Nao modifica arquivos ou bancos.

classificar_status_homologacao_tuss <- function(dados, expectativas = NULL) {

  # 1. Validar estrutura

  if (!is.data.frame(dados)) {
    stop("Entrada deve ser um data.frame.")
  }

  if (ncol(dados) != 104L) {
    stop("Estrutura da Silver inesperada.")
  }

  campos <- c(
    "status_tuss",
    "codigo_tuss_candidato",
    "codigo_tuss_homologado"
  )

  if (!all(campos %in% names(dados))) {
    stop("Campos TUSS obrigatorios ausentes.")
  }

  if (
    "status_homologacao_tuss" %in% names(dados)
  ) {
    stop("Status de homologacao TUSS ja existe.")
  }

  # 2. Funcoes auxiliares

  limpar <- function(x) {

    x <- as.character(x)

    x[is.na(x)] <- ""

    trimws(x)
  }

  codigo_valido <- function(x) {

    grepl(
      "^[0-9]{8}$",
      x
    )
  }

  # 3. Preparar campos

  candidato <- limpar(
    dados[["codigo_tuss_candidato"]]
  )

  homologado <- limpar(
    dados[["codigo_tuss_homologado"]]
  )

  status_inicial <- limpar(
    dados[["status_tuss"]]
  )

  # 4. Validar formato dos codigos

  if (
    !all(
      candidato == "" |
      codigo_valido(candidato)
    ) ||
    !all(
      homologado == "" |
      codigo_valido(homologado)
    )
  ) {
    stop("Formato de codigo TUSS invalido.")
  }

  # 5. Classificar origem dos codigos

  com_candidato <- codigo_valido(candidato)

  corrigidos <- (
    !com_candidato &
    codigo_valido(homologado)
  )

  sem_codigo <- !codigo_valido(homologado)

  # 7. Confirmar preservacao dos candidatos

  if (!all(
    candidato[com_candidato] ==
      homologado[com_candidato]
  )) {
    stop(
      "Codigo candidato diverge do codigo final."
    )
  }

  # 8. Conferir status inicial dos candidatos

  if (!all(
    status_inicial[com_candidato] ==
      "PREFIXO_EXTRAIDO_NAO_VALIDADO"
  )) {
    stop(
      "Status inicial dos candidatos inconsistente."
    )
  }

  # 9. Conferir status inicial dos corrigidos

  if (!all(
    status_inicial[corrigidos] ==
      "MARCADOR_0_SEM_CODIGO"
  )) {
    stop(
      "Status inicial dos corrigidos inconsistente."
    )
  }

  # 10. Conferir status dos registros sem codigo

  sem_codigo_bloqueio <- (
    sem_codigo &
    status_inicial == "MARCADOR_HIFEN_SEM_CODIGO"
  )

  sem_codigo_pendente <- (
    sem_codigo &
    status_inicial %in% c(
      "MARCADOR_0_SEM_CODIGO",
      "SEM_CODIGO_OUTRO_STATUS"
    )
  )

  if (!all(sem_codigo_bloqueio | sem_codigo_pendente | !sem_codigo)) {
    stop(
      "Status inicial dos registros sem codigo inconsistente."
    )
  }

  # 11. Reconstruir status de homologacao

  status_final <- ifelse(
    codigo_valido(homologado),
    "CODIGO_TUSS22_ASSOCIADO",
    ifelse(
      sem_codigo_bloqueio,
      "MARCADOR_HIFEN_SEM_CODIGO",
      "SEM_CODIGO_PENDENTE_REVISAO"
    )
  )

  # 12. Validar resultado

  if (
    length(status_final) != nrow(dados) ||
    anyNA(status_final)
  ) {
    stop(
      "Distribuicao final dos status TUSS inesperada."
    )
  }

  conferir_expectativas(
    "12_status_homologacao_tuss",
    list(
      registros = nrow(dados),
      codigo_associado = sum(status_final == "CODIGO_TUSS22_ASSOCIADO"),
      sem_codigo_bloqueio = sum(status_final == "MARCADOR_HIFEN_SEM_CODIGO"),
      sem_codigo_pendente = sum(status_final == "SEM_CODIGO_PENDENTE_REVISAO")
    ),
    expectativas
  )

  # 13. Acrescentar somente a nova coluna

  resultado <- dados

  resultado[["status_homologacao_tuss"]] <-
    status_final

  # 14. Verificar preservacao integral

  if (
    nrow(resultado) != nrow(dados) ||
    ncol(resultado) != 105L ||
    !identical(
      names(resultado),
      c(
        names(dados),
        "status_homologacao_tuss"
      )
    ) ||
    !identical(
      resultado[names(dados)],
      dados
    )
  ) {
    stop(
      "As colunas anteriores foram alteradas."
    )
  }

  # 15. Retornar Silver enriquecida

  resultado
}

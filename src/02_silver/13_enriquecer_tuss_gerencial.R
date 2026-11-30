
# ENRIQUECIMENTO GERENCIAL TUSS
#
# Reconstrucao de dois campos historicos:
#
# codigo_tuss_visualizacao
# status_tuss_gerencial
#
# Fontes:
# - codigo_tuss_candidato
# - codigo_tuss_homologado
# - status_tuss
# - status_homologacao_tuss
#
# Nao consulta a Silver historica.
# Nao altera os campos anteriores.
# Nao modifica arquivos ou bancos.
#
# A nomenclatura "homologado" e historica.
# Nao comprova homologacao formal.
#
# Sem codigo fora de bloqueio: PENDENTE_REVISAO_TUSS
# (nao ocorre na fotografia de referencia).

enriquecer_tuss_gerencial <- function(dados, expectativas = NULL) {

  # 1. Validar estrutura

  if (!is.data.frame(dados)) {
    stop("Entrada deve ser um data.frame.")
  }

  if (ncol(dados) != 105L) {
    stop("Estrutura de entrada inesperada.")
  }

  if (anyDuplicated(names(dados)) != 0L) {
    stop("Existem nomes de colunas duplicados.")
  }

  campos <- c(
    "codigo_tuss_candidato",
    "codigo_tuss_homologado",
    "status_tuss",
    "status_homologacao_tuss"
  )

  if (!all(campos %in% names(dados))) {
    stop("Campos TUSS obrigatorios ausentes.")
  }

  novos_campos <- c(
    "codigo_tuss_visualizacao",
    "status_tuss_gerencial"
  )

  if (any(novos_campos %in% names(dados))) {
    stop("Campos gerenciais TUSS ja existem.")
  }

  # 2. Recuperar campos validados

  candidato <- as.character(
    dados[["codigo_tuss_candidato"]]
  )

  codigo_final <- as.character(
    dados[["codigo_tuss_homologado"]]
  )

  status_inicial <- as.character(
    dados[["status_tuss"]]
  )

  status_final <- as.character(
    dados[["status_homologacao_tuss"]]
  )

  # 3. Validar formato dos codigos

  codigo_valido <- function(x) {

    !is.na(x) &
      grepl("^[0-9]{8}$", x)

  }

  if (
    !all(
      is.na(candidato) |
        codigo_valido(candidato)
    ) ||
    !all(
      is.na(codigo_final) |
        codigo_valido(codigo_final)
    )
  ) {
    stop("Codigo TUSS ausente ou formato invalido.")
  }

  # 4. Classificar origem dos codigos

  com_candidato <- codigo_valido(candidato)

  corrigidos <- (
    !com_candidato &
    codigo_valido(codigo_final)
  )

  sem_codigo <- is.na(codigo_final)

  # 6. Garantir que os candidatos nao foram substituidos

  if (!all(
    candidato[com_candidato] ==
      codigo_final[com_candidato]
  )) {
    stop("Codigo TUSS candidato diverge do final.")
  }

  # 7. Validar status de origem

  if (
    anyNA(status_inicial) ||
    anyNA(status_final)
  ) {
    stop("Existem status TUSS ausentes.")
  }

  if (!all(
    status_inicial[com_candidato] ==
      "PREFIXO_EXTRAIDO_NAO_VALIDADO"
  )) {
    stop("Status dos candidatos inconsistente.")
  }

  if (!all(
    status_inicial[corrigidos] ==
      "MARCADOR_0_SEM_CODIGO"
  )) {
    stop("Status dos codigos corrigidos inconsistente.")
  }

  bloqueio <- sem_codigo &
    status_final == "MARCADOR_HIFEN_SEM_CODIGO"

  pendente <- sem_codigo &
    status_final == "SEM_CODIGO_PENDENTE_REVISAO"

  if (
    !all(bloqueio | pendente | !sem_codigo) ||
    !all(status_inicial[bloqueio] == "MARCADOR_HIFEN_SEM_CODIGO") ||
    !all(status_inicial[pendente] %in% c(
      "MARCADOR_0_SEM_CODIGO", "SEM_CODIGO_OUTRO_STATUS"
    ))
  ) {
    stop("Status dos bloqueios inconsistente.")
  }

  # 8. Validar status TUSS final

  if (!all(
    status_final[!sem_codigo] ==
      "CODIGO_TUSS22_ASSOCIADO"
  )) {
    stop("Status TUSS final dos codigos inconsistente.")
  }

  # 9. Reconstruir codigo de visualizacao

  codigo_visualizacao <- codigo_final

  # Nao substituir NA por hifen ou string vazia.

  # 10. Reconstruir status gerencial

  status_gerencial <- rep(
    "NAO_APLICAVEL_BLOQUEIO",
    nrow(dados)
  )

  status_gerencial[!sem_codigo] <-
    "CODIGO_ASSOCIADO"

  status_gerencial[pendente] <-
    "PENDENTE_REVISAO_TUSS"

  conferir_expectativas(
    "13_tuss_gerencial",
    list(
      registros = nrow(dados),
      codigo_associado = sum(status_gerencial == "CODIGO_ASSOCIADO"),
      nao_aplicavel_bloqueio = sum(status_gerencial == "NAO_APLICAVEL_BLOQUEIO"),
      pendente_revisao = sum(status_gerencial == "PENDENTE_REVISAO_TUSS")
    ),
    expectativas
  )

  # 11. Acrescentar somente dois novos campos

  resultado <- dados

  resultado[["codigo_tuss_visualizacao"]] <-
    codigo_visualizacao

  resultado[["status_tuss_gerencial"]] <-
    status_gerencial

  # 12. Validar preservacao estrutural

  if (
    nrow(resultado) != nrow(dados) ||
    ncol(resultado) != 107L
  ) {
    stop("Estrutura final inesperada.")
  }

  if (!identical(
    names(resultado),
    c(names(dados), novos_campos)
  )) {
    stop("Ordem das colunas foi alterada.")
  }

  if (!identical(
    resultado[names(dados)],
    dados
  )) {
    stop("Colunas anteriores foram modificadas.")
  }

  # 13. Validar coerencia dos campos gerenciais

  if (!identical(
    resultado[["codigo_tuss_visualizacao"]],
    codigo_final
  )) {
    stop("Codigo de visualizacao inconsistente.")
  }

  if (
    anyNA(resultado[["status_tuss_gerencial"]]) ||
    !all(
      resultado[["status_tuss_gerencial"]][bloqueio] ==
        "NAO_APLICAVEL_BLOQUEIO"
    )
  ) {
    stop("Status gerencial inconsistente.")
  }

  # 14. Retornar Silver enriquecida

  resultado
}


# ENRIQUECIMENTO CONTROLADO DO CARATER TUSS-23
#
# Campos produzidos:
# codigo_tuss23_carater
# descricao_tuss23_ref
# status_homologacao_carater
#
# Fonte do mapeamento:
# referencias_publicas/tuss23_carater_ans_fhir_202309.csv
#
# Referencia documental: ANS FHIR 202309.
# Conferencia do pacote TISS 202609: PENDENTE.
# Homologacao formal: PENDENTE.
#
# Regras:
# Eletivo -> 1
# Urgencia -> 2
# Emergencia -> 2
# Ausente -> codigo e descricao NA
#
# Nao consulta a Silver historica.
# Nao modifica bancos ou arquivos.
# Nao altera campos anteriores.

enriquecer_carater_tuss23 <- function(
  dados,
  arquivo_referencia,
  expectativas = NULL
) {

  # 1. Validar entrada

  if (!is.data.frame(dados)) {
    stop("Entrada deve ser um data.frame.")
  }

  if (ncol(dados) != 108L) {
    stop("Estrutura de entrada inesperada.")
  }

  if (anyDuplicated(names(dados)) != 0L) {
    stop("Existem nomes de colunas duplicados.")
  }

  campos_obrigatorios <- c(
    "carater_operacional_padronizado",
    "status_tuss"
  )

  novos_campos <- c(
    "codigo_tuss23_carater",
    "descricao_tuss23_ref",
    "status_homologacao_carater"
  )

  if (!all(campos_obrigatorios %in% names(dados))) {
    stop("Campos obrigatorios ausentes.")
  }

  if (any(novos_campos %in% names(dados))) {
    stop("Campos TUSS-23 ja existem.")
  }

  # 2. Validar arquivo da referencia

  if (
    length(arquivo_referencia) != 1L ||
    is.na(arquivo_referencia) ||
    !file.exists(arquivo_referencia)
  ) {
    stop("Referencia TUSS-23 nao encontrada.")
  }

  if (!requireNamespace("digest", quietly = TRUE)) {
    stop("Pacote digest nao disponivel.")
  }

  sha_esperado <- sha_aprovado(arquivo_referencia)

  sha_atual <- digest::digest(
    file = arquivo_referencia,
    algo = "sha256"
  )

  if (!identical(sha_atual, sha_esperado)) {
    stop("Integridade da referencia TUSS-23 comprometida.")
  }

  # 3. Ler referencia como texto

  referencia <- utils::read.csv(
    arquivo_referencia,
    colClasses = "character",
    check.names = FALSE,
    stringsAsFactors = FALSE,
    na.strings = NULL,
    fileEncoding = "UTF-8"
  )

  campos_referencia <- c(
    "carater_operacional",
    "codigo_tuss23",
    "descricao_tuss23",
    "versao_fhir_ans",
    "origem_depara",
    "url_documentacao_ans",
    "conferencia_pacote_tiss_202609"
  )

  if (
    !identical(names(referencia), campos_referencia) ||
    nrow(referencia) != 3L ||
    ncol(referencia) != 7L
  ) {
    stop("Estrutura da referencia TUSS-23 inesperada.")
  }

  # 4. Validar preenchimento da referencia

  preenchidos <- vapply(
    referencia,
    function(x) {
      all(
        !is.na(x) &
        nzchar(trimws(x))
      )
    },
    logical(1)
  )

  if (!all(preenchidos)) {
    stop("Referencia TUSS-23 possui valores ausentes.")
  }

  if (
    anyDuplicated(
      referencia$carater_operacional
    ) != 0L
  ) {
    stop("Categorias duplicadas na referencia.")
  }

  # 5. Validar categorias e codigos previstos

  categorias_esperadas <- c(
    "Eletivo",
    "Urgência",
    "Emergência"
  )

  codigos_esperados <- c(
    "1",
    "2",
    "2"
  )

  descricoes_esperadas <- c(
    "Eletivo",
    "Urgência/Emergência",
    "Urgência/Emergência"
  )

  pos_ref <- match(
    categorias_esperadas,
    referencia$carater_operacional
  )

  if (
    anyNA(pos_ref) ||
    !identical(
      sort(referencia$carater_operacional),
      sort(categorias_esperadas)
    )
  ) {
    stop("Categorias da referencia inconsistentes.")
  }

  if (
    !identical(
      referencia$codigo_tuss23[pos_ref],
      codigos_esperados
    ) ||
    !identical(
      referencia$descricao_tuss23[pos_ref],
      descricoes_esperadas
    )
  ) {
    stop("Codigos ou descricoes TUSS-23 inesperados.")
  }

  # 6. Validar metadados documentais

  if (
    !all(
      referencia$versao_fhir_ans == "202309"
    ) ||
    !all(
      nzchar(trimws(referencia$origem_depara))
    ) ||
    !all(
      referencia$conferencia_pacote_tiss_202609 ==
        "PENDENTE"
    )
  ) {
    stop("Metadados documentais inconsistentes.")
  }

  # 7. Recuperar carater operacional

  carater <- as.character(
    dados[["carater_operacional_padronizado"]]
  )

  desconhecidos <- (
    !is.na(carater) &
    !(carater %in% categorias_esperadas)
  )

  if (any(desconhecidos)) {
    stop("Carater operacional nao reconhecido.")
  }

  # 9. Construir mapeamento a partir da referencia

  indice <- match(
    carater,
    referencia$carater_operacional
  )

  codigo <- referencia$codigo_tuss23[indice]

  descricao <- referencia$descricao_tuss23[indice]

  status <- ifelse(
    is.na(carater),
    "AUSENTE_NA_ORIGEM",
    "MAPEADO_PARA_TUSS23"
  )

  # 10. Validar tratamento de ausencias

  if (
    !identical(is.na(codigo), is.na(carater)) ||
    !identical(is.na(descricao), is.na(carater)) ||
    anyNA(status)
  ) {
    stop("Tratamento das ausencias inconsistente.")
  }

  # 12. Conferir registros bloqueados

  status_tuss <- as.character(
    dados[["status_tuss"]]
  )

  if (anyNA(status_tuss)) {
    stop("Status TUSS anterior possui valores ausentes.")
  }

  bloqueios <- which(
    status_tuss == "MARCADOR_HIFEN_SEM_CODIGO"
  )

  if (
    !all(is.na(carater[bloqueios])) ||
    !all(is.na(codigo[bloqueios])) ||
    !all(is.na(descricao[bloqueios])) ||
    !all(
      status[bloqueios] == "AUSENTE_NA_ORIGEM"
    )
  ) {
    stop("Tratamento TUSS-23 dos bloqueios incorreto.")
  }

  conferir_expectativas(
    "15_carater_tuss23",
    list(
      registros = nrow(dados),
      eletivo = sum(carater == "Eletivo", na.rm = TRUE),
      urgencia = sum(carater == "Urgência", na.rm = TRUE),
      emergencia = sum(carater == "Emergência", na.rm = TRUE),
      carater_ausente = sum(is.na(carater)),
      codigo_1 = sum(codigo == "1", na.rm = TRUE),
      codigo_2 = sum(codigo == "2", na.rm = TRUE),
      bloqueios = length(bloqueios)
    ),
    expectativas
  )

  # 13. Acrescentar exclusivamente os novos campos

  resultado <- dados

  resultado[["codigo_tuss23_carater"]] <- codigo

  resultado[["descricao_tuss23_ref"]] <- descricao

  resultado[["status_homologacao_carater"]] <- status

  # 14. Conferir preservacao da estrutura anterior

  if (
    nrow(resultado) != nrow(dados) ||
    ncol(resultado) != 111L ||
    !identical(
      names(resultado),
      c(names(dados), novos_campos)
    ) ||
    !identical(
      resultado[names(dados)],
      dados
    )
  ) {
    stop("Estrutura anterior foi alterada.")
  }

  # 15. Retornar Silver enriquecida

  resultado
}

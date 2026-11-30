
# ENRIQUECIMENTO CONTROLADO DO ATENDIMENTO
#
# Campo produzido:
# atendimento_homologado
#
# Regras:
# 1. Preservar atendimento_base.
# 2. Bloqueios de agenda permanecem sem atendimento.
# 3. Aplicar um unico ajuste DQ reauditado, se o registro
#    estiver presente na extracao.
#
# O campo original Atendimento nunca e modificado.
#
# A nomenclatura homologado pertence ao esquema historico.
# A homologacao final do ajuste ainda esta pendente.
#
# Nao consulta a Silver historica.
# Nao modifica bancos ou arquivos.

enriquecer_atendimento <- function(
  dados,
  arquivo_ajuste,
  expectativas = NULL
) {

  # 1. Validar estrutura

  if (!is.data.frame(dados)) {
    stop("Entrada deve ser um data.frame.")
  }

  if (ncol(dados) != 107L) {
    stop("Estrutura de entrada inesperada.")
  }

  if (anyDuplicated(names(dados)) != 0L) {
    stop("Existem colunas duplicadas.")
  }

  campos <- c(
    "Sequência interna",
    "Atendimento",
    "atendimento_base",
    "classificacao_agenda_base",
    "status_tuss",
    "status_homologacao_tuss",
    "codigo_tuss_homologado"
  )

  if (!all(campos %in% names(dados))) {
    stop("Campos obrigatorios ausentes.")
  }

  if ("atendimento_homologado" %in% names(dados)) {
    stop("Campo atendimento_homologado ja existe.")
  }

  # 2. Verificar referencia privada

  if (!file.exists(arquivo_ajuste)) {
    stop("Referencia privada nao encontrada.")
  }

  if (!requireNamespace("digest", quietly = TRUE)) {
    stop("Pacote digest nao disponivel.")
  }

  sha_esperado <- sha_aprovado(arquivo_ajuste)

  sha_atual <- digest::digest(
    file = arquivo_ajuste,
    algo = "sha256"
  )

  if (!identical(sha_atual, sha_esperado)) {
    stop("Integridade da referencia DQ comprometida.")
  }

  # 3. Ler referencia como texto

  ajuste <- utils::read.csv(
    arquivo_ajuste,
    colClasses = "character",
    check.names = FALSE,
    stringsAsFactors = FALSE,
    na.strings = NULL,
    fileEncoding = "UTF-8"
  )

  campos_ajuste <- c(
    "sequencia_interna",
    "campo_homologado",
    "valor_informado",
    "origem_decisao",
    "data_informacao",
    "situacao"
  )

  if (
    !identical(names(ajuste), campos_ajuste) ||
    nrow(ajuste) != 1L
  ) {
    stop("Estrutura da referencia DQ inesperada.")
  }

  preenchidos <- vapply(
    ajuste,
    function(x) {
      all(
        !is.na(x) &
        nzchar(trimws(x))
      )
    },
    logical(1)
  )

  if (!all(preenchidos)) {
    stop("Referencia DQ possui campos ausentes.")
  }

  # 4. Validar situacao documental

  if (
    ajuste$campo_homologado !=
      "atendimento_homologado" ||
    ajuste$situacao !=
      "REAUDITADO_DQ_PENDENTE_HOMOLOGACAO_FINAL"
  ) {
    stop("Situacao documental inesperada.")
  }

  # 5. Preparar campos da Silver

  chave <- trimws(
    as.character(dados[["Sequência interna"]])
  )

  original <- as.character(
    dados[["Atendimento"]]
  )

  base <- as.character(
    dados[["atendimento_base"]]
  )

  agenda <- as.character(
    dados[["classificacao_agenda_base"]]
  )

  status_inicial <- as.character(
    dados[["status_tuss"]]
  )

  status_final <- as.character(
    dados[["status_homologacao_tuss"]]
  )

  codigo_final <- as.character(
    dados[["codigo_tuss_homologado"]]
  )

  # 6. Validar identificadores

  if (
    anyNA(chave) ||
    any(!nzchar(chave)) ||
    anyDuplicated(chave) != 0L
  ) {
    stop("Identificadores internos inconsistentes.")
  }

  if (anyNA(base)) {
    stop("Atendimento base possui valores NA inesperados.")
  }

  # 7. Identificar os bloqueios

  bloqueios <- which(
    status_inicial ==
      "MARCADOR_HIFEN_SEM_CODIGO"
  )

  if (
    anyNA(status_inicial) ||
    anyNA(status_final)
  ) {
    stop("Status TUSS ausente.")
  }

  if (
    !all(is.na(agenda[bloqueios])) ||
    !all(is.na(codigo_final[bloqueios])) ||
    !all(
      status_final[bloqueios] ==
        "MARCADOR_HIFEN_SEM_CODIGO"
    )
  ) {
    stop("Registros bloqueados inconsistentes.")
  }

  # Sem codigo fora dos bloqueios: somente pendentes de revisao.

  sem_codigo_fora <- setdiff(
    which(is.na(codigo_final)),
    bloqueios
  )

  if (!all(
    status_final[sem_codigo_fora] ==
      "SEM_CODIGO_PENDENTE_REVISAO"
  )) {
    stop("Existem registros sem codigo fora dos bloqueios.")
  }

  # Os codigos existentes devem ter oito digitos.

  outros <- which(!is.na(codigo_final))

  if (!all(
    grepl("^[0-9]{8}$", codigo_final[outros])
  )) {
    stop("Codigo TUSS final invalido.")
  }

  # 8. Localizar a unica correcao

  chave_ajuste <- trimws(
    ajuste$sequencia_interna
  )

  pos_ajuste <- match(
    chave_ajuste,
    chave
  )

  if (length(pos_ajuste) != 1L) {
    stop("Registro do ajuste DQ nao localizado.")
  }

  # Ajuste de registro fora desta extracao nao se aplica.

  aplicar_ajuste <- !is.na(pos_ajuste)

  if (aplicar_ajuste && pos_ajuste %in% bloqueios) {
    stop("Ajuste DQ aponta para registro bloqueado.")
  }

  # 9. Validar contexto do registro corrigido

  if (aplicar_ajuste && (
    is.na(agenda[pos_ajuste]) ||
    agenda[pos_ajuste] != "Encaixe" ||
    status_inicial[pos_ajuste] !=
      "PREFIXO_EXTRAIDO_NAO_VALIDADO" ||
    status_final[pos_ajuste] !=
      "CODIGO_TUSS22_ASSOCIADO"
  )) {
    stop("Contexto do ajuste DQ inconsistente.")
  }

  # O valor original deve permanecer no campo base.

  if (aplicar_ajuste && !identical(
    original[pos_ajuste],
    base[pos_ajuste]
  )) {
    stop("Atendimento original diverge do campo base.")
  }

  if (!identical(
    original[bloqueios],
    base[bloqueios]
  )) {
    stop("Atendimento original dos bloqueios foi alterado.")
  }

  # 10. Validar valor informado

  valor_corrigido <- as.character(
    ajuste$valor_informado
  )

  if (
    length(valor_corrigido) != 1L ||
    is.na(valor_corrigido) ||
    !nzchar(trimws(valor_corrigido)) ||
    (aplicar_ajuste && identical(
      valor_corrigido,
      base[pos_ajuste]
    ))
  ) {
    stop("Valor do ajuste DQ invalido.")
  }

  # 11. Construir campo enriquecido

  atendimento_final <- base

  # Bloqueios nao representam atendimento realizado.

  atendimento_final[bloqueios] <-
    NA_character_

  # Aplicar somente o ajuste reauditado.

  if (aplicar_ajuste) {
    atendimento_final[pos_ajuste] <-
      valor_corrigido
  }

  # 12. Validar distribuicao

  if (!identical(
    which(is.na(atendimento_final)),
    bloqueios
  )) {
    stop("Distribuicao final de atendimentos inesperada.")
  }

  conferir_expectativas(
    "14_atendimento",
    list(
      registros = nrow(dados),
      bloqueios = length(bloqueios),
      ajustes_aplicados = as.integer(aplicar_ajuste),
      atendimentos_preenchidos = sum(!is.na(atendimento_final))
    ),
    expectativas
  )

  # 13. Acrescentar somente a nova coluna

  resultado <- dados

  resultado[["atendimento_homologado"]] <-
    atendimento_final

  # 14. Confirmar preservacao integral

  if (
    nrow(resultado) != nrow(dados) ||
    ncol(resultado) != 108L ||
    !identical(
      names(resultado),
      c(
        names(dados),
        "atendimento_homologado"
      )
    ) ||
    !identical(
      resultado[names(dados)],
      dados
    )
  ) {
    stop("Colunas anteriores foram alteradas.")
  }

  # 15. Retornar Silver enriquecida

  resultado
}

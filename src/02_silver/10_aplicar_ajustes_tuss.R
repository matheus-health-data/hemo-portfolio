# APLICACAO DE CORRECOES TUSS REAUDITADAS
# Fonte: CSV controlado com correcoes documentadas.
# As correcoes ainda aguardam homologacao formal.
# Nao consulta a Silver historica.
# Nao modifica bancos ou arquivos de referencia.

aplicar_ajustes_tuss <- function(dados, arquivo_ajustes, expectativas = NULL) {

  if (!is.data.frame(dados)) {
    stop('Entrada deve ser um data.frame.')
  }

  campos <- c(
    'Sequência interna',
    'codigo_tuss_candidato',
    'status_tuss',
    'Status da agenda'
  )

  if (!all(campos %in% names(dados))) {
    stop('Campos obrigatorios da Silver ausentes.')
  }

  if ('codigo_tuss_homologado' %in% names(dados)) {
    stop('Campo codigo_tuss_homologado ja existe.')
  }

  if (!file.exists(arquivo_ajustes)) {
    stop('Arquivo privado de ajustes nao encontrado.')
  }

  if (!requireNamespace('digest', quietly = TRUE)) {
    stop('Pacote digest nao disponivel.')
  }

  sha_esperado <- sha_aprovado(arquivo_ajustes)

  sha_atual <- digest::digest(
    file = arquivo_ajustes,
    algo = 'sha256'
  )

  if (!identical(sha_atual, sha_esperado)) {
    stop('SHA256 da fonte privada divergente.')
  }

  ajustes <- utils::read.csv(
    arquivo_ajustes,
    fileEncoding = 'UTF-8',
    colClasses = 'character',
    check.names = FALSE,
    stringsAsFactors = FALSE,
    na.strings = NULL
  )

  campos_ajuste <- c(
    'sequencia_interna',
    'campo_homologado',
    'valor_informado',
    'origem_decisao',
    'data_informacao',
    'situacao'
  )

  if (!identical(names(ajustes), campos_ajuste)) {
    stop('Estrutura da fonte de ajustes divergente.')
  }

  if (nrow(ajustes) == 0L) {
    stop('Quantidade de correcoes TUSS inesperada.')
  }

  preenchidos <- vapply(
    ajustes,
    function(x) all(!is.na(x) & nzchar(trimws(x))),
    logical(1)
  )

  if (!all(preenchidos)) {
    stop('Correcoes possuem campos nao preenchidos.')
  }

  if (!all(
    ajustes$campo_homologado == 'codigo_tuss_homologado'
  )) {
    stop('Fonte contem ajuste de outro campo.')
  }

  if (!all(
    ajustes$situacao ==
      'REAUDITADO_DQ_PENDENTE_HOMOLOGACAO_FINAL'
  )) {
    stop('Situacao documental inesperada.')
  }

  codigos_ajustados <- trimws(
    ajustes$valor_informado
  )

  if (!all(grepl('^[0-9]{8}$', codigos_ajustados))) {
    stop('Codigos TUSS corrigidos invalidos.')
  }

  chave <- trimws(
    as.character(dados[['Sequência interna']])
  )

  chave_ajustes <- trimws(
    ajustes$sequencia_interna
  )

  if (
    anyNA(chave) ||
    any(!nzchar(chave)) ||
    anyDuplicated(chave) != 0L ||
    anyDuplicated(chave_ajustes) != 0L
  ) {
    stop('Problema de integridade nas chaves.')
  }

  # Correcoes de registros fora desta extracao nao se aplicam.

  posicoes <- match(chave_ajustes, chave)

  presentes <- !is.na(posicoes)

  ajustes_fora_da_extracao <- sum(!presentes)

  posicoes <- posicoes[presentes]

  codigos_ajustados <- codigos_ajustados[presentes]

  candidatos <- trimws(
    as.character(dados[['codigo_tuss_candidato']])
  )

  candidatos[
    is.na(candidatos) | !nzchar(candidatos)
  ] <- NA_character_

  formatos_validos <- (
    is.na(candidatos) |
    grepl('^[0-9]{8}$', candidatos)
  )

  if (!all(formatos_validos)) {
    stop('Codigos candidatos com formato invalido.')
  }

  if (!all(is.na(candidatos[posicoes]))) {
    stop('Correcao tenta sobrescrever codigo candidato.')
  }

  agenda <- trimws(
    as.character(dados[['Status da agenda']])
  )

  status <- trimws(
    as.character(dados[['status_tuss']])
  )

  if (
    anyNA(agenda[posicoes]) ||
    anyNA(status[posicoes]) ||
    !all(agenda[posicoes] == 'Executada') ||
    !all(status[posicoes] == 'MARCADOR_0_SEM_CODIGO')
  ) {
    stop('Correcoes incompatíveis com agenda ou status TUSS.')
  }

  codigos_finais <- candidatos

  codigos_finais[posicoes] <- codigos_ajustados

  # Executadas sem codigo e sem correcao permanecem sem codigo
  # e seguem como pendentes de revisao nas etapas seguintes.

  executadas_sem_codigo_pendentes <- sum(
    is.na(codigos_finais) &
    !is.na(agenda) &
    agenda == 'Executada'
  )

  conferir_expectativas(
    '10_ajustes_tuss',
    list(
      ajustes_aplicados = length(posicoes),
      ajustes_fora_da_extracao = ajustes_fora_da_extracao,
      executadas_sem_codigo_pendentes = executadas_sem_codigo_pendentes,
      sem_codigo_final = sum(is.na(codigos_finais))
    ),
    expectativas
  )

  resultado <- dados

  resultado$codigo_tuss_homologado <- codigos_finais

  if (!identical(resultado[names(dados)], dados)) {
    stop('Colunas anteriores foram alteradas.')
  }

  if (
    nrow(resultado) != nrow(dados) ||
    ncol(resultado) != ncol(dados) + 1L
  ) {
    stop('Estrutura da Silver inesperada.')
  }

  resultado
}

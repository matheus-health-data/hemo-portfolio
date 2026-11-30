# CLASSIFICACAO INICIAL TUSS
# Reproduz a classificacao historica da Silver.
# Nao realiza homologacao final.
# Nao altera campos originais.
#
# Sem codigo e status da agenda diferente de Executada/Bloqueada:
# SEM_CODIGO_OUTRO_STATUS (nao ocorre na fotografia de referencia).

classificar_status_tuss <- function(dados, expectativas = NULL) {

  if (!is.data.frame(dados)) {
    stop('Entrada deve ser um data.frame.')
  }

  campos <- c(
    'codigo_tuss_candidato',
    'Status da agenda'
  )

  if (!all(campos %in% names(dados))) {
    stop('Campos obrigatorios nao encontrados.')
  }

  if ('status_tuss' %in% names(dados)) {
    stop('Campo status_tuss ja existe.')
  }

  codigo <- trimws(
    as.character(dados[['codigo_tuss_candidato']])
  )

  agenda <- trimws(
    as.character(dados[['Status da agenda']])
  )

  codigo[is.na(codigo)] <- ''

  codigo_valido <- grepl(
    '^[0-9]{8}$',
    codigo
  )

  sem_codigo <- codigo == ''

  if (!all(codigo_valido | sem_codigo)) {
    stop('Formato de codigo TUSS nao previsto.')
  }

  status <- rep(
    NA_character_,
    nrow(dados)
  )

  status[codigo_valido] <-
    'PREFIXO_EXTRAIDO_NAO_VALIDADO'

  status[
    sem_codigo & !is.na(agenda) & agenda == 'Executada'
  ] <- 'MARCADOR_0_SEM_CODIGO'

  status[
    sem_codigo & !is.na(agenda) & agenda == 'Bloqueada'
  ] <- 'MARCADOR_HIFEN_SEM_CODIGO'

  status[
    sem_codigo & is.na(status)
  ] <- 'SEM_CODIGO_OUTRO_STATUS'

  if (anyNA(status)) {
    stop('Existem registros sem classificacao TUSS prevista.')
  }

  conferir_expectativas(
    '09_status_tuss',
    list(
      prefixo_extraido = sum(status == 'PREFIXO_EXTRAIDO_NAO_VALIDADO'),
      marcador_0_sem_codigo = sum(status == 'MARCADOR_0_SEM_CODIGO'),
      marcador_hifen_sem_codigo = sum(status == 'MARCADOR_HIFEN_SEM_CODIGO'),
      sem_codigo_outro_status = sum(status == 'SEM_CODIGO_OUTRO_STATUS')
    ),
    expectativas
  )

  saida <- dados

  saida$status_tuss <- status

  stopifnot(
    nrow(saida) == nrow(dados),
    ncol(saida) == ncol(dados) + 1L,
    identical(saida[names(dados)], dados)
  )

  saida
}

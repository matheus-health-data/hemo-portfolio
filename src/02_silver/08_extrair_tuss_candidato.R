# EXTRACAO DO CODIGO TUSS CANDIDATO
# Origem: campo Procedimento TUSS do Tasy
# Nao altera campos originais.
# Nao realiza homologacao final.

extrair_tuss_candidato <- function(dados) {
  if (!is.data.frame(dados)) {
    stop('Entrada deve ser um data.frame.')
  }

  if (!('Procedimento TUSS' %in% names(dados))) {
    stop('Campo Procedimento TUSS nao encontrado.')
  }

  if ('codigo_tuss_candidato' %in% names(dados)) {
    stop('Campo codigo_tuss_candidato ja existe.')
  }

  origem <- trimws(
    as.character(dados[['Procedimento TUSS']])
  )

  origem[is.na(origem)] <- ''

  encontrados <- regmatches(
    origem,
    gregexpr(
      '(?<![0-9])[0-9]{8}(?![0-9])',
      origem,
      perl = TRUE
    )
  )

  quantidade <- lengths(encontrados)

  if (any(quantidade > 1L)) {
    stop('Multiplos codigos TUSS no mesmo registro.')
  }

  codigo <- vapply(
    encontrados,
    function(x) {
      if (length(x) == 1L) {
        x[[1L]]
      } else {
        NA_character_
      }
    },
    character(1)
  )

  saida <- dados

  saida$codigo_tuss_candidato <- codigo

  stopifnot(
    nrow(saida) == nrow(dados)
  )

  saida
}

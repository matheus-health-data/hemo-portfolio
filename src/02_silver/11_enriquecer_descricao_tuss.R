
# RECONSTRUCAO DAS DESCRICOES TUSS-22
#
# Fonte geral: catalogo JSON TUSS-22.
# Fonte de excecao: CSV privado com integridade SHA256.
#
# A excecao preserva compatibilidade historica.
# Nao representa homologacao formal.
#
# Nao consulta a Silver historica.
# Nao modifica arquivos ou bancos.

enriquecer_descricao_tuss <- function(
  dados,
  arquivo_json,
  arquivo_excecao,
  expectativas = NULL
) {

  # 1. Validar entrada

  if (!is.data.frame(dados)) {
    stop("Entrada deve ser um data.frame.")
  }

  campos <- c(
    "Procedimento",
    "codigo_tuss_candidato",
    "codigo_tuss_homologado"
  )

  if (!all(campos %in% names(dados))) {
    stop("Campos obrigatorios ausentes na Silver.")
  }

  if ("descricao_tuss_ans_ref" %in% names(dados)) {
    stop("Campo descricao_tuss_ans_ref ja existe.")
  }

  if (!file.exists(arquivo_json)) {
    stop("Catalogo JSON TUSS nao encontrado.")
  }

  if (!file.exists(arquivo_excecao)) {
    stop("Referencia privada da excecao nao encontrada.")
  }

  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Pacote jsonlite nao disponivel.")
  }

  if (!requireNamespace("digest", quietly = TRUE)) {
    stop("Pacote digest nao disponivel.")
  }

  if (ncol(dados) != 103L) {
    stop("Estrutura de entrada inesperada.")
  }

  # 2. Verificar integridade da excecao

  sha_esperado <- sha_aprovado(arquivo_excecao)

  sha_atual <- digest::digest(
    file = arquivo_excecao,
    algo = "sha256"
  )

  if (!identical(sha_atual, sha_esperado)) {
    stop("SHA256 da excecao TUSS divergente.")
  }

  # 3. Ler catalogo JSON

  catalogo <- jsonlite::fromJSON(
    arquivo_json,
    simplifyVector = FALSE
  )

  if (length(catalogo) == 0L) {
    stop("Catalogo JSON TUSS vazio.")
  }

  ids <- vapply(
    catalogo,
    function(x) as.character(x$id),
    character(1)
  )

  descricoes_json <- vapply(
    catalogo,
    function(x) as.character(x$display_name),
    character(1)
  )

  if (
    anyDuplicated(ids) != 0L ||
    anyNA(ids) ||
    anyNA(descricoes_json) ||
    !all(grepl("^[0-9]{8}$", ids)) ||
    !all(nzchar(trimws(descricoes_json)))
  ) {
    stop("Integridade do catalogo JSON comprometida.")
  }

  # 4. Ler referencia privada da excecao

  excecao <- utils::read.csv(
    arquivo_excecao,
    fileEncoding = "UTF-8",
    colClasses = "character",
    check.names = FALSE,
    stringsAsFactors = FALSE,
    na.strings = NULL
  )

  campos_excecao <- c(
    "procedimento",
    "codigo_tuss",
    "descricao_excecao",
    "descricao_catalogo_json",
    "prioridade",
    "motivo_revisao",
    "status_final",
    "status_evidencia_formal",
    "motivo_preservacao"
  )

  if (
    !identical(names(excecao), campos_excecao) ||
    nrow(excecao) != 1L
  ) {
    stop("Estrutura da referencia de excecao inesperada.")
  }

  preenchidos <- vapply(
    excecao,
    function(x) {
      all(!is.na(x) & nzchar(trimws(x)))
    },
    logical(1)
  )

  if (!all(preenchidos)) {
    stop("Referencia de excecao possui campos vazios.")
  }

  # 5. Conferir controle documental

  if (
    excecao$prioridade != "REGULAR" ||
    excecao$motivo_revisao != "REVISAO_REGULAR" ||
    excecao$status_final !=
      "CONFERIDO_AGUARDA_REGISTRO_FORMAL" ||
    excecao$status_evidencia_formal !=
      "PENDENTE_DATA_RESPONSAVEL_PARECER" ||
    excecao$motivo_preservacao !=
      "COMPATIBILIDADE_SILVER_HISTORICA"
  ) {
    stop("Situacao documental da excecao inesperada.")
  }

  # 6. Funcoes auxiliares

  limpar <- function(x) {
    x <- trimws(as.character(x))
    x[is.na(x)] <- ""
    x
  }

  codigo_valido <- function(x) {
    grepl("^[0-9]{8}$", x)
  }

  remover_acentos <- function(x) {

    resultado <- iconv(
      x,
      from = "",
      to = "ASCII//TRANSLIT",
      sub = "?"
    )

    if (anyNA(resultado)) {
      stop("Falha na remocao de acentos.")
    }

    resultado
  }

  padronizar_espacos <- function(x) {
    gsub(
      "[[:space:]]+",
      " ",
      trimws(x)
    )
  }

  # 7. Preparar os codigos

  candidato <- limpar(
    dados[["codigo_tuss_candidato"]]
  )

  homologado <- limpar(
    dados[["codigo_tuss_homologado"]]
  )

  procedimento <- limpar(
    dados[["Procedimento"]]
  )

  if (
    !all(candidato == "" | codigo_valido(candidato)) ||
    !all(homologado == "" | codigo_valido(homologado))
  ) {
    stop("Formato de codigo TUSS inesperado.")
  }

  com_candidato <- codigo_valido(candidato)

  corrigidos <- (
    !com_candidato &
    codigo_valido(homologado)
  )

  sem_codigo <- !codigo_valido(homologado)

  if (!all(
    candidato[com_candidato] ==
      homologado[com_candidato]
  )) {
    stop("Codigo candidato diverge do codigo final.")
  }

  # 8. Relacionar codigos ao catalogo JSON

  pos_json <- match(
    homologado,
    ids
  )

  if (anyNA(pos_json[!sem_codigo])) {
    stop("Existem codigos TUSS sem referencia no JSON.")
  }

  # 9. Aplicar regra geral

  descricao <- rep(
    NA_character_,
    nrow(dados)
  )

  # Codigos candidatos:
  # descricao literal do catalogo.

  descricao[com_candidato] <-
    descricoes_json[pos_json[com_candidato]]

  # Codigos corrigidos:
  # remover acentos e padronizar espacos.

  descricao[corrigidos] <-
    padronizar_espacos(
      remover_acentos(
        descricoes_json[pos_json[corrigidos]]
      )
    )

  # 10. Validar origem da excecao

  codigo_excecao <- trimws(
    excecao$codigo_tuss
  )

  if (!codigo_valido(codigo_excecao)) {
    stop("Codigo TUSS da excecao invalido.")
  }

  pos_codigo_excecao <- match(
    codigo_excecao,
    ids
  )

  if (is.na(pos_codigo_excecao)) {
    stop("Codigo da excecao ausente no JSON.")
  }

  descricao_json_excecao <-
    descricoes_json[pos_codigo_excecao]

  if (
    !identical(
      excecao$descricao_catalogo_json,
      descricao_json_excecao
    ) ||
    identical(
      excecao$descricao_excecao,
      descricao_json_excecao
    )
  ) {
    stop("Descricao da excecao inconsistente com JSON.")
  }

  # 11. Identificar a excecao por procedimento e codigo
  # Nao utilizar identificadores de atendimento.

  linhas_excecao <- which(
    com_candidato &
    procedimento == trimws(excecao$procedimento) &
    candidato == codigo_excecao
  )

  if (!all(
    descricao[linhas_excecao] ==
      descricao_json_excecao
  )) {
    stop("Regra geral da excecao inconsistente.")
  }

  # 12. Aplicar descricao historica excepcional

  descricao[linhas_excecao] <-
    excecao$descricao_excecao

  # 13. Verificar preenchimento

  if (
    !identical(is.na(descricao), sem_codigo) ||
    any(!nzchar(descricao[!is.na(descricao)]))
  ) {
    stop("Distribuicao final de descricoes inesperada.")
  }

  conferir_expectativas(
    "11_descricao_tuss",
    list(
      registros = nrow(dados),
      com_candidato = sum(com_candidato),
      corrigidos = sum(corrigidos),
      sem_codigo = sum(sem_codigo),
      codigos_no_catalogo = sum(!is.na(pos_json)),
      linhas_excecao = length(linhas_excecao),
      descricoes_preenchidas = sum(!is.na(descricao))
    ),
    expectativas
  )

  # 14. Acrescentar somente a nova coluna

  resultado <- dados

  resultado$descricao_tuss_ans_ref <- descricao

  if (
    nrow(resultado) != nrow(dados) ||
    ncol(resultado) != 104L ||
    !identical(
      names(resultado)[1:103],
      names(dados)
    ) ||
    !identical(
      resultado[names(dados)],
      dados
    )
  ) {
    stop("Colunas anteriores foram alteradas.")
  }

  resultado
}

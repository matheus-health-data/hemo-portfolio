
# EXPORTACAO DA PLANILHA DE REVISAO TUSS
#
# Entrada: resultado de auditar_tuss() (02_auditar_tuss.R).
# Saida: CSV (UTF-8 com BOM, separador ;) na pasta segura,
#        um par procedimento/codigo por linha.
#
# Colunas de decisao ficam em branco para preenchimento
# pelo faturamento / coordenacao:
#   decisao (MANTER | CORRIGIR | INVESTIGAR), codigo_correto,
#   responsavel, data_decisao, justificativa.
#
# O parecer tecnico e sugestao de triagem, nao decisao.
#
# RESTRICOES:
# - Somente pares agregados; sem dados individuais.
# - Nao sobrescreve arquivo existente.

pareceres_tecnicos_tuss <- function() {

  p <- function(codigo, padrao, classe, sugestao, motivo) {
    data.frame(
      codigo_tuss = codigo,
      padrao_procedimento = padrao,
      classificacao_tecnica = classe,
      codigo_sugerido = sugestao,
      parecer_tecnico = motivo,
      stringsAsFactors = FALSE
    )
  }

  # Exemplos (dados sinteticos). Em uso real, os pareceres refletem a
  # revisao tecnica de cada par procedimento/codigo da instituicao.
  rbind(
    p("30912105", "bloqueio", "PROVAVEL_ERRO", "31602118",
      "Bloqueio anestesico registrado com codigo de procedimento cardiologico"),
    p("40812049", "angio", "CONFIRMAR", "40812049 (quantidade por vaso)",
      "Codigo cobrado por vaso; quantidade nao representada no modelo atual")
  )
}

exportar_revisao_tuss <- function(auditoria, pasta_destino) {

  pares <- auditoria$pares

  if (!is.data.frame(pares) || nrow(pares) == 0L) {
    stop("Auditoria TUSS sem pares.", call. = FALSE)
  }

  if (!dir.exists(pasta_destino)) {
    dir.create(pasta_destino, recursive = TRUE)
  }

  destino <- file.path(
    pasta_destino,
    paste0("revisao_tuss_", format(Sys.Date(), "%Y%m%d"), ".csv")
  )

  if (file.exists(destino)) {
    stop("Planilha de revisao ja existe. Nenhum arquivo substituido.", call. = FALSE)
  }

  # 1. Associar pareceres por codigo e padrao do procedimento

  pareceres <- pareceres_tecnicos_tuss()

  normalizar <- function(x) {
    x[is.na(x)] <- ""
    tolower(iconv(x, from = "", to = "ASCII//TRANSLIT", sub = ""))
  }

  proc_norm <- normalizar(pares$procedimento_tasy)

  classe <- rep("", nrow(pares))
  sugerido <- rep("", nrow(pares))
  parecer <- rep("", nrow(pares))
  usados <- rep(0L, nrow(pareceres))

  for (k in seq_len(nrow(pareceres))) {
    alvo <- pares$codigo_tuss == pareceres$codigo_tuss[k] &
      grepl(pareceres$padrao_procedimento[k], proc_norm, fixed = TRUE)
    classe[alvo] <- pareceres$classificacao_tecnica[k]
    sugerido[alvo] <- pareceres$codigo_sugerido[k]
    parecer[alvo] <- pareceres$parecer_tecnico[k]
    usados[k] <- sum(alvo)
  }

  if (any(usados == 0L)) {
    stop(
      "Parecer sem par correspondente: ",
      paste(pareceres$codigo_tuss[usados == 0L], collapse = ", "),
      call. = FALSE
    )
  }

  classe[classe == "" & pares$revisar] <- "PROVAVELMENTE_CORRETO"
  classe[classe == "" & nzchar(pares$codigo_tuss)] <- "SEM_ALERTA"
  classe[classe == ""] <- "SEM_CODIGO"

  # 2. Montar planilha

  planilha <- data.frame(
    procedimento_tasy = pares$procedimento_tasy,
    codigo_tuss_atual = pares$codigo_tuss,
    descricao_ans = ifelse(is.na(pares$descricao_ans), "", pares$descricao_ans),
    origem = pares$origem,
    agendamentos = pares$agendamentos,
    similaridade = pares$similaridade,
    classificacao_tecnica = classe,
    codigo_sugerido = sugerido,
    parecer_tecnico = parecer,
    decisao = "",
    codigo_correto = "",
    responsavel = "",
    data_decisao = "",
    justificativa = "",
    stringsAsFactors = FALSE
  )

  ordem_classe <- c("PROVAVEL_ERRO", "CONFIRMAR", "PROVAVELMENTE_CORRETO", "SEM_ALERTA", "SEM_CODIGO")

  planilha <- planilha[
    order(match(planilha$classificacao_tecnica, ordem_classe), -planilha$agendamentos),
  ]

  stopifnot(sum(planilha$agendamentos) == auditoria$resumo$registros)

  # 3. Gravar com BOM para abertura correta no Excel

  con <- file(destino, open = "w", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)

  writeLines("﻿", con, sep = "")

  utils::write.table(
    planilha,
    con,
    sep = ";",
    dec = ",",
    row.names = FALSE,
    na = "",
    qmethod = "double"
  )

  cat("\nPLANILHA DE REVISAO TUSS\n\n")
  cat("Arquivo:", destino, "\n")
  cat("Pares:", nrow(planilha), "\n")
  print(table(planilha$classificacao_tecnica)[ordem_classe[ordem_classe %in% planilha$classificacao_tecnica]])

  invisible(destino)
}

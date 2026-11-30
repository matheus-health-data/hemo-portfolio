
# AUDITORIA DE COBERTURA E CONSISTENCIA TUSS
#
# Entrada:
# - Silver de 111 colunas em memoria (pipeline 07).
# - Catalogo publico TUSS-22 (JSON com vigencia).
#
# Verificacoes:
# 1. Origem do codigo final (extraido, corrigido, sem codigo).
# 2. Vigencia do codigo TUSS-22 na data do agendamento.
# 3. Concordancia procedimento Tasy x codigo TUSS
#    (um procedimento com varios codigos e vice-versa).
# 4. Similaridade textual entre a descricao do Tasy e a
#    descricao ANS, para triagem de codigos suspeitos.
#
# RESTRICOES:
# - Somente leitura; nao grava arquivos.
# - Retorna apenas agregados por par procedimento/codigo.
# - Nao retorna nem imprime registros individuais.
# - A similaridade textual e triagem, nao decisao.

auditar_tuss <- function(silver, arquivo_catalogo) {

  # 1. Validar entrada

  campos <- c(
    "Data",
    "Procedimento",
    "Status da agenda",
    "codigo_tuss_candidato",
    "codigo_tuss_homologado"
  )

  if (
    !is.data.frame(silver) ||
    !all(campos %in% names(silver))
  ) {
    stop("Silver sem os campos TUSS esperados.", call. = FALSE)
  }

  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Pacote jsonlite nao disponivel.", call. = FALSE)
  }

  limpar <- function(x) {
    x <- trimws(as.character(x))
    x[is.na(x)] <- ""
    x
  }

  candidato <- limpar(silver[["codigo_tuss_candidato"]])
  codigo <- limpar(silver[["codigo_tuss_homologado"]])
  procedimento <- limpar(silver[["Procedimento"]])
  agenda <- limpar(silver[["Status da agenda"]])

  # 2. Origem do codigo final

  origem <- ifelse(
    nzchar(candidato),
    "EXTRAIDO_DO_TASY",
    ifelse(
      nzchar(codigo),
      "CORRECAO_REAUDITADA",
      "SEM_CODIGO"
    )
  )

  # 3. Ler catalogo com vigencia

  catalogo <- jsonlite::fromJSON(
    arquivo_catalogo,
    simplifyVector = FALSE
  )

  campo <- function(nome) {
    vapply(
      catalogo,
      function(x) {
        v <- if (nome %in% names(x)) x[[nome]] else x$extras[[nome]]
        if (is.null(v)) NA_character_ else as.character(v)
      },
      character(1)
    )
  }

  ref <- data.frame(
    id = campo("id"),
    descricao_ans = campo("display_name"),
    inicio_vigencia = campo("inicio_vigencia"),
    fim_vigencia = campo("fim_vigencia"),
    stringsAsFactors = FALSE
  )

  if (anyDuplicated(ref$id) != 0L) {
    stop("Catalogo TUSS-22 com codigos duplicados.", call. = FALSE)
  }

  converter_data_ref <- function(x) {
    x[x %in% c("-", "")] <- NA_character_
    as.Date(x, format = "%Y-%m-%d")
  }

  ref$inicio <- converter_data_ref(ref$inicio_vigencia)
  ref$fim <- converter_data_ref(ref$fim_vigencia)

  pos <- match(codigo, ref$id)

  com_codigo <- nzchar(codigo)

  # 4. Vigencia na data do agendamento

  data_texto <- substr(limpar(silver[["Data"]]), 1L, 10L)

  data_agenda <- as.Date(data_texto, format = "%d/%m/%Y")

  iso <- is.na(data_agenda) & grepl("^[0-9]{4}-", data_texto)

  data_agenda[iso] <- as.Date(data_texto[iso], format = "%Y-%m-%d")

  vigencia <- rep("SEM_CODIGO", nrow(silver))

  vigencia[com_codigo & is.na(pos)] <- "CODIGO_AUSENTE_NO_CATALOGO"

  avaliar <- com_codigo & !is.na(pos)

  inicio <- ref$inicio[pos]
  fim <- ref$fim[pos]

  vigencia[avaliar & is.na(data_agenda)] <- "DATA_AGENDA_NAO_INTERPRETADA"

  ok_data <- avaliar & !is.na(data_agenda)

  antes <- ok_data & !is.na(inicio) & data_agenda < inicio
  depois <- ok_data & !is.na(fim) & data_agenda > fim

  # O catalogo traz somente a vigencia da versao atual do termo.
  # Data anterior ao inicio pode indicar republicacao do termo,
  # nao necessariamente codigo incorreto: conferir historico ANS.
  # Data posterior ao fim indica termo encerrado na data.

  vigencia[ok_data] <- "VIGENTE_NA_DATA"
  vigencia[antes] <- "ANTERIOR_A_VERSAO_ATUAL_DO_TERMO"
  vigencia[depois] <- "APOS_O_FIM_DA_VIGENCIA"

  # 5. Similaridade textual (triagem)

  vazias <- c(
    "de", "da", "do", "das", "dos", "e", "com", "sem", "por",
    "em", "na", "no", "nas", "nos", "a", "o", "as", "os",
    "para", "ou", "ao", "aos", "um", "uma"
  )

  tokens <- function(x) {
    x[is.na(x)] <- ""
    x <- tolower(iconv(x, from = "", to = "ASCII//TRANSLIT", sub = ""))
    x <- gsub("[^a-z0-9]+", " ", x)
    lapply(
      strsplit(trimws(x), " +"),
      function(t) unique(t[nchar(t) >= 3L & !(t %in% vazias)])
    )
  }

  similaridade <- function(a, b) {
    mapply(
      function(x, y) {
        if (length(x) == 0L || length(y) == 0L) return(NA_real_)
        length(intersect(x, y)) / min(length(x), length(y))
      },
      tokens(a),
      tokens(b),
      USE.NAMES = FALSE
    )
  }

  # 6. Agregar por par procedimento / codigo / origem

  chave_par <- paste(procedimento, codigo, origem, sep = "\r")

  pares_idx <- split(seq_len(nrow(silver)), chave_par)

  pares <- do.call(
    rbind,
    lapply(
      pares_idx,
      function(i) {
        p <- pos[i[1L]]
        data.frame(
          procedimento_tasy = procedimento[i[1L]],
          codigo_tuss = codigo[i[1L]],
          origem = origem[i[1L]],
          descricao_ans = if (is.na(p)) NA_character_ else ref$descricao_ans[p],
          agendamentos = length(i),
          executados = sum(agenda[i] == "Executada"),
          anterior_versao_atual = sum(
            vigencia[i] == "ANTERIOR_A_VERSAO_ATUAL_DO_TERMO"
          ),
          apos_fim_vigencia = sum(
            vigencia[i] == "APOS_O_FIM_DA_VIGENCIA"
          ),
          stringsAsFactors = FALSE
        )
      }
    )
  )

  rownames(pares) <- NULL

  pares$similaridade <- round(
    similaridade(pares$procedimento_tasy, pares$descricao_ans),
    2
  )

  # 7. Concordancia procedimento x codigo

  pares_cod <- unique(pares[nzchar(pares$codigo_tuss), c("procedimento_tasy", "codigo_tuss")])

  codigos_por_proc <- table(pares_cod$procedimento_tasy)
  procs_por_codigo <- table(pares_cod$codigo_tuss)

  pares$proc_com_varios_codigos <-
    pares$procedimento_tasy %in% names(codigos_por_proc[codigos_por_proc > 1L])

  pares$codigo_com_varios_procs <-
    pares$codigo_tuss %in% names(procs_por_codigo[procs_por_codigo > 1L])

  pares$revisar <- (
    nzchar(pares$codigo_tuss) & (
      is.na(pares$similaridade) |
      pares$similaridade < 0.3 |
      pares$proc_com_varios_codigos |
      pares$apos_fim_vigencia > 0L
    )
  )

  pares <- pares[
    order(!pares$revisar, pares$similaridade, -pares$agendamentos),
  ]

  rownames(pares) <- NULL

  # 8. Resumo

  resumo <- list(
    registros = nrow(silver),
    origem = table(origem, useNA = "ifany"),
    vigencia = table(vigencia, useNA = "ifany"),
    procedimentos_distintos = length(unique(procedimento[com_codigo])),
    codigos_distintos = length(unique(codigo[com_codigo])),
    procedimentos_com_varios_codigos = sum(codigos_por_proc > 1L),
    codigos_com_varios_procedimentos = sum(procs_por_codigo > 1L),
    pares_total = sum(nzchar(pares$codigo_tuss)),
    pares_para_revisar = sum(pares$revisar),
    agendamentos_em_pares_para_revisar = sum(pares$agendamentos[pares$revisar])
  )

  stopifnot(
    sum(pares$agendamentos) == nrow(silver),
    sum(resumo$origem) == nrow(silver),
    sum(resumo$vigencia) == nrow(silver)
  )

  invisible(list(resumo = resumo, pares = pares))
}

imprimir_auditoria_tuss <- function(auditoria, largura = 55L) {

  r <- auditoria$resumo

  cat("\nAUDITORIA TUSS\n\n")
  cat("Registros:", r$registros, "\n")

  cat("\nORIGEM DO CODIGO FINAL\n")
  print(r$origem)

  cat("\nVIGENCIA TUSS-22 NA DATA DO AGENDAMENTO\n")
  print(r$vigencia)

  cat("\nCONCORDANCIA\n")
  cat("Procedimentos distintos com codigo:", r$procedimentos_distintos, "\n")
  cat("Codigos TUSS distintos:", r$codigos_distintos, "\n")
  cat("Procedimentos com mais de um codigo:", r$procedimentos_com_varios_codigos, "\n")
  cat("Codigos com mais de um procedimento:", r$codigos_com_varios_procedimentos, "\n")

  cat("\nTRIAGEM\n")
  cat("Pares procedimento/codigo:", r$pares_total, "\n")
  cat("Pares para revisar:", r$pares_para_revisar, "\n")
  cat("Agendamentos nesses pares:", r$agendamentos_em_pares_para_revisar, "\n")

  p <- auditoria$pares[auditoria$pares$revisar, ]

  if (nrow(p) > 0L) {
    cortar <- function(x) ifelse(nchar(x) > largura, paste0(substr(x, 1L, largura - 3L), "..."), x)
    cat("\nPARES PARA REVISAR (agregados, sem dados individuais)\n\n")
    print(
      data.frame(
        procedimento_tasy = cortar(p$procedimento_tasy),
        codigo = p$codigo_tuss,
        descricao_ans = cortar(p$descricao_ans),
        n = p$agendamentos,
        sim = p$similaridade,
        varios_cod = p$proc_com_varios_codigos,
        ant_versao = p$anterior_versao_atual,
        pos_fim = p$apos_fim_vigencia,
        origem = p$origem
      ),
      row.names = FALSE,
      right = FALSE
    )
  }

  invisible(auditoria)
}


# CONSOLIDACAO DE EXTRACOES DA SILVER
#
# Entrada: lista nomeada de Silvers (111 colunas), uma por extracao,
#          na ordem de ingestao. Nome = id_extracao (MD5 do export).
#
# Regra (sem sobrescrever):
# - A primeira ocorrencia de cada Sequencia interna e preservada.
# - Extracoes seguintes acrescentam somente chaves novas.
# - Diferencas em chaves repetidas sao apenas relatadas (agregadas
#   por campo), nunca aplicadas.
# - Excecao: o Status da agenda pode AVANCAR (transicoes_status_permitidas,
#   ex.: Agendado -> Executada). Nesse caso atualizam-se somente os campos
#   de campos_status_atualizaveis; todo o resto permanece o original.
#   Retrocesso ou transicao nao prevista interrompe para revisao.
#
# Protecao: campos homonimos no export (classificacao da agenda e
# nome do usuario original) sao conferidos nas chaves repetidas;
# baixa concordancia indica troca de colunas e interrompe.
#
# Saida: Silver consolidada com a coluna id_extracao ao final.
# Somente memoria; nao grava arquivos; nao exibe registros.

transicoes_status_permitidas <- function() {
  c("Agendado -> Executada")
}

campos_status_atualizaveis <- function() {
  c("Status da agenda", "Duração", "Tempo do procedimento")
}

# Campos derivados que nao podem divergir quando o status avanca
campos_dependentes_status <- function() {
  c(
    "codigo_tuss_candidato", "status_tuss", "codigo_tuss_homologado",
    "status_homologacao_tuss", "status_tuss_gerencial",
    "atendimento_homologado", "codigo_tuss23_carater"
  )
}

consolidar_extracoes <- function(silvers, concordancia_minima = 0.9) {

  if (
    !is.list(silvers) || length(silvers) == 0L ||
    is.null(names(silvers)) || anyNA(names(silvers)) ||
    any(!nzchar(names(silvers))) || anyDuplicated(names(silvers)) != 0L
  ) {
    stop("Informe uma lista nomeada de Silvers (nome = id_extracao).", call. = FALSE)
  }

  colunas <- names(silvers[[1L]])

  if ("id_extracao" %in% colunas) {
    stop("Silver ja contem id_extracao.", call. = FALSE)
  }

  for (k in seq_along(silvers)) {
    if (!is.data.frame(silvers[[k]]) || !identical(names(silvers[[k]]), colunas)) {
      stop("Extracao com esquema diferente: ", names(silvers)[k], call. = FALSE)
    }
  }

  chave_de <- function(s) trimws(as.character(s[["Sequência interna"]]))

  homonimos <- c(
    "classificacao_agenda_codigo", "classificacao_agenda_descricao",
    "nome_usuario_original_pos24", "nome_usuario_original_pos58"
  )

  igual <- function(a, b) {
    a <- as.character(a); b <- as.character(b)
    (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
  }

  consolidada <- silvers[[1L]]
  consolidada$id_extracao <- names(silvers)[1L]

  relatorio <- list()
  diferencas <- list()
  atualizacoes <- list()

  for (k in seq_along(silvers)) {

    s <- silvers[[k]]
    id <- names(silvers)[k]
    chave <- chave_de(s)

    if (anyNA(chave) || any(!nzchar(chave)) || anyDuplicated(chave) != 0L) {
      stop("Chaves invalidas na extracao ", id, call. = FALSE)
    }

    if (k == 1L) {
      relatorio[[k]] <- data.frame(
        id_extracao = id, registros = nrow(s), novos = nrow(s),
        ja_existentes = 0L, existentes_com_diferenca = 0L,
        status_atualizados = 0L,
        stringsAsFactors = FALSE
      )
      next
    }

    existentes <- chave_de(consolidada)
    repetidos <- chave %in% existentes

    # Conferir campos homonimos e diferencas nas chaves repetidas

    n_dif <- 0L
    n_status <- 0L

    if (any(repetidos)) {

      atual <- s[repetidos, colunas, drop = FALSE]
      anterior <- consolidada[match(chave[repetidos], existentes), colunas, drop = FALSE]

      iguais <- vapply(colunas, function(c) igual(atual[[c]], anterior[[c]]), logical(sum(repetidos)))
      iguais <- matrix(iguais, nrow = sum(repetidos), dimnames = list(NULL, colunas))

      if (sum(repetidos) >= 10L) {
        taxa <- colMeans(iguais[, homonimos, drop = FALSE])
        if (any(taxa < concordancia_minima)) {
          stop(
            "Possivel troca de campos homonimos na extracao ", id, ": ",
            paste(names(taxa)[taxa < concordancia_minima], collapse = ", "),
            call. = FALSE
          )
        }
      }

      por_campo <- colSums(!iguais)
      n_dif <- sum(rowSums(!iguais) > 0L)

      if (any(por_campo > 0L)) {
        diferencas[[length(diferencas) + 1L]] <- data.frame(
          id_extracao = id,
          campo = names(por_campo)[por_campo > 0L],
          registros_diferentes = unname(por_campo[por_campo > 0L]),
          stringsAsFactors = FALSE
        )
      }

      # Avanco do status da agenda

      st_ant <- as.character(anterior[["Status da agenda"]])
      st_novo <- as.character(atual[["Status da agenda"]])

      mudou <- !igual(st_ant, st_novo)
      transicao <- paste(st_ant, st_novo, sep = " -> ")
      permitida <- transicao %in% transicoes_status_permitidas()

      if (any(mudou & !permitida)) {
        stop(
          "Transicao de status nao permitida na extracao ", id, ": ",
          paste(unique(transicao[mudou & !permitida]), collapse = ", "),
          call. = FALSE
        )
      }

      n_status <- sum(mudou)

      if (any(mudou)) {

        dependentes <- intersect(campos_dependentes_status(), colunas)

        if (!all(iguais[mudou, dependentes, drop = FALSE])) {
          stop(
            "Status avancou com campos TUSS derivados divergentes na extracao ", id,
            ". Revisar antes de consolidar.",
            call. = FALSE
          )
        }

        destino <- match(chave[repetidos][mudou], existentes)

        for (campo in intersect(campos_status_atualizaveis(), colunas)) {
          consolidada[[campo]][destino] <- atual[[campo]][mudou]
        }

        tab <- table(transicao[mudou])
        atualizacoes[[length(atualizacoes) + 1L]] <- data.frame(
          id_extracao = id,
          transicao = names(tab),
          registros = as.integer(tab),
          stringsAsFactors = FALSE
        )
      }
    }

    novos <- s[!repetidos, , drop = FALSE]

    if (nrow(novos) > 0L) {
      novos$id_extracao <- id
      consolidada <- rbind(consolidada, novos)
    }

    relatorio[[k]] <- data.frame(
      id_extracao = id, registros = nrow(s), novos = sum(!repetidos),
      ja_existentes = sum(repetidos), existentes_com_diferenca = n_dif,
      status_atualizados = n_status,
      stringsAsFactors = FALSE
    )
  }

  rownames(consolidada) <- NULL

  relatorio <- do.call(rbind, relatorio)

  diferencas <- if (length(diferencas) > 0L) {
    d <- do.call(rbind, diferencas)
    d[order(d$id_extracao, -d$registros_diferentes), ]
  } else {
    data.frame(id_extracao = character(), campo = character(), registros_diferentes = integer())
  }
  rownames(diferencas) <- NULL

  atualizacoes <- if (length(atualizacoes) > 0L) {
    do.call(rbind, atualizacoes)
  } else {
    data.frame(id_extracao = character(), transicao = character(), registros = integer())
  }

  stopifnot(
    anyDuplicated(chave_de(consolidada)) == 0L,
    nrow(consolidada) == sum(relatorio$novos),
    identical(names(consolidada), c(colunas, "id_extracao"))
  )

  invisible(list(
    silver = consolidada,
    relatorio = relatorio,
    diferencas = diferencas,
    atualizacoes_status = atualizacoes
  ))
}

imprimir_consolidacao <- function(consolidacao) {
  cat("\nCONSOLIDACAO DE EXTRACOES\n\n")
  print(consolidacao$relatorio, row.names = FALSE)
  cat("\nTotal consolidado:", nrow(consolidacao$silver), "agendamentos\n")
  if (nrow(consolidacao$atualizacoes_status) > 0L) {
    cat("\nSTATUS DA AGENDA ATUALIZADO (somente campos de status)\n\n")
    print(consolidacao$atualizacoes_status, row.names = FALSE)
  }
  if (nrow(consolidacao$diferencas) > 0L) {
    cat("\nDIFERENCAS NAS CHAVES REPETIDAS (demais campos nao aplicados; versao original preservada)\n\n")
    print(consolidacao$diferencas, row.names = FALSE)
  }
  invisible(consolidacao)
}

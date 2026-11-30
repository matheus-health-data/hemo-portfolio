
# APOIO AOS TESTES
#
# Todos os testes usam somente dados SINTETICOS.
# Nenhum teste le a Bronze, a Silver real ou referencias privadas.

raiz_projeto <- function() {
  atual <- normalizePath(getwd(), winslash = "/")
  repeat {
    if (file.exists(file.path(atual, "hemo-portfolio.Rproj"))) return(atual)
    pai <- dirname(atual)
    if (identical(pai, atual)) stop("Raiz do projeto nao encontrada.")
    atual <- pai
  }
}

arquivo_projeto <- function(...) file.path(raiz_projeto(), ...)

carregar_scripts <- function(pasta, arquivos) {
  ambiente <- new.env(parent = baseenv())
  for (f in arquivos) sys.source(arquivo_projeto(pasta, f), envir = ambiente)
  ambiente
}

catalogo_tuss22 <- function() arquivo_projeto("referencias_publicas", "tuss-22.json")

# O catalogo TUSS-22 e publico, mas nao e versionado (*.json no .gitignore).
pular_sem_catalogo <- function() {
  testthat::skip_if_not(file.exists(catalogo_tuss22()), "Catalogo TUSS-22 ausente")
}

# Silver sintetica no estado apos o script 06 (100 colunas)
silver_sintetica_06 <- function() {
  d <- data.frame(
    "Sequência interna" = sprintf("S%02d", 1:10),
    "Procedimento TUSS" = c("30911079 - CATE", "30911079 - CATE", "30912105 - STENT", "30911079 - CATE",
                            "40812049 - ANGIO", "30911079", "", "", "", ""),
    "Procedimento" = c("PROC EXC", "PROC EXC", "STENT", "CATE", "ANGIO", "CATE",
                       "STENT SEM COD", "CATE SEM COD", "", ""),
    "Status da agenda" = c(rep("Executada", 8), "Bloqueada", "Agendado"),
    "Atendimento" = c(as.character(101:108), "", "110"),
    "classificacao_agenda_base" = c("Habitual", "Encaixe", "Habitual", "Habitual", "Encaixe",
                                    "Habitual", "Habitual", "Habitual", NA, "Habitual"),
    "carater_operacional_padronizado" = c("Eletivo", "Urgência", "Eletivo", "Emergência", "Eletivo",
                                          NA, "Eletivo", "Urgência", NA, "Eletivo"),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  d$atendimento_base <- d$Atendimento
  for (k in seq_len(100L - ncol(d))) d[[paste0("filler_", k)]] <- "x"
  d
}

# Referencias controladas sinteticas (estrutura real, conteudo ficticio)
referencias_controladas_sinteticas <- function(pasta) {
  cat_json <- jsonlite::fromJSON(catalogo_tuss22(), simplifyVector = FALSE)
  desc <- cat_json[[which(vapply(cat_json, `[[`, "", "id") == "30911079")]]$display_name

  arquivos <- list(
    ajustes = file.path(pasta, "ajustes.csv"),
    excecao = file.path(pasta, "excecao.csv"),
    atendimento = file.path(pasta, "atendimento.csv")
  )

  utils::write.csv(data.frame(
    sequencia_interna = c("S07", "X1", "X2", "X3", "X4"),
    campo_homologado = "codigo_tuss_homologado",
    valor_informado = c("30912105", rep("30911079", 4)),
    origem_decisao = "TESTE", data_informacao = "2026-10-29",
    situacao = "REAUDITADO_DQ_PENDENTE_HOMOLOGACAO_FINAL"
  ), arquivos$ajustes, row.names = FALSE, fileEncoding = "UTF-8")

  utils::write.csv(data.frame(
    procedimento = "PROC EXC", codigo_tuss = "30911079",
    descricao_excecao = "Descricao historica", descricao_catalogo_json = desc,
    prioridade = "REGULAR", motivo_revisao = "REVISAO_REGULAR",
    status_final = "CONFERIDO_AGUARDA_REGISTRO_FORMAL",
    status_evidencia_formal = "PENDENTE_DATA_RESPONSAVEL_PARECER",
    motivo_preservacao = "COMPATIBILIDADE_SILVER_HISTORICA"
  ), arquivos$excecao, row.names = FALSE, fileEncoding = "UTF-8")

  utils::write.csv(data.frame(
    sequencia_interna = "ZZZ", campo_homologado = "atendimento_homologado",
    valor_informado = "999", origem_decisao = "TESTE", data_informacao = "2026-10-29",
    situacao = "REAUDITADO_DQ_PENDENTE_HOMOLOGACAO_FINAL"
  ), arquivos$atendimento, row.names = FALSE, fileEncoding = "UTF-8")

  # Hash aprovado de cada referencia (arquivo irmao .sha256)
  for (a in arquivos) aprovar_referencia(a)

  arquivos
}

# Grava <arquivo>.sha256 com o hash atual: simula a aprovacao da referencia.
aprovar_referencia <- function(arquivo) {
  writeLines(digest::digest(file = arquivo, algo = "sha256"), paste0(arquivo, ".sha256"))
  invisible(arquivo)
}


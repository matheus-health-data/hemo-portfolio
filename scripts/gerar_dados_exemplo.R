
# GERACAO DE DADOS SINTETICOS
#
# Cria, em dados_exemplo/ (ou em HEMO_PASTA_SEGURA), um ambiente completo
# com dados 100% FICTICIOS, no mesmo layout do export da agenda:
#
# - dados/brutos/export_agenda_1.txt  (1a extracao, UTF-8 com tabulacao)
# - dados/brutos/export_agenda_2.txt  (2a extracao, sobreposta a 1a, com
#   agendamentos novos e status que avancam de Agendado para Executada)
# - extracoes.csv                     (ordem de ingestao)
# - referencias_controladas/          (ajustes TUSS, excecao e ajuste de
#                                      atendimento, cada um com .sha256)
# - segredos/sal_pseudonimo.txt       (segredo aleatorio local)
#
# Nenhum nome, chave ou valor corresponde a pessoas ou registros reais.
#
# Uso (na raiz do projeto, com o catalogo TUSS-22 em referencias_publicas/):
#   source("scripts/gerar_dados_exemplo.R"); gerar_dados_exemplo()

gerar_dados_exemplo <- function(
  pasta_projeto = getwd(),
  n = 360L,
  semente = 20261015L
) {

  for (pacote in c("digest", "jsonlite")) {
    if (!requireNamespace(pacote, quietly = TRUE)) stop("Pacote ausente: ", pacote, call. = FALSE)
  }

  set.seed(semente)

  seguro <- Sys.getenv("HEMO_PASTA_SEGURA", unset = file.path(pasta_projeto, "dados_exemplo"))

  if (dir.exists(seguro) && length(list.files(seguro, recursive = TRUE)) > 0L) {
    stop("Pasta de dados de exemplo ja existe e nao esta vazia: ", seguro, call. = FALSE)
  }

  for (p in c("dados/brutos", "referencias_controladas", "segredos")) {
    dir.create(file.path(seguro, p), recursive = TRUE, showWarnings = FALSE)
  }

  catalogo_arquivo <- file.path(pasta_projeto, "referencias_publicas", "tuss-22.json")

  if (!file.exists(catalogo_arquivo)) {
    stop("Catalogo TUSS-22 ausente em referencias_publicas/tuss-22.json (ver README).", call. = FALSE)
  }

  sys.source(file.path(pasta_projeto, "src", "02_silver", "01_contrato_campos_tasy.R"), envir = environment())

  sorteio <- function(valores, pesos = NULL) sample(valores, n, replace = TRUE, prob = pesos)

  # 1. Procedimentos (codigos TUSS-22 reais do catalogo; textos ficticios)

  procedimentos <- data.frame(
    texto = c(
      "CATETERISMO CARDIACO E/OU D COM CINEANGIOCORONARIOGRAFIA",
      "ANGIOPLASTIA CORONARIANA COM IMPLANTE DE STENT",
      "ANGIOGRAFIA CEREBRAL",
      "BLOQUEIO DE NERVO PERIFERICO",
      "IMPLANTE DE MARCA-PASSO TEMPORARIO",
      "ANGIOPLASTIA TRANSLUMINAL PERCUTANEA",
      "CATETERISMO CARDIACO DIREITO E ESQUERDO",
      "CATETERISMO CARDIACO HISTORICO"
    ),
    codigo = c("30911079", "30912105", "40812049", "31602118", "30904099",
               "40813177", "30911044", "30911079"),
    especialidade = c("Cardiologia", "Cardiologia", "Neurocirurgia", "Anestesiologia",
                      "Cardiologia", "Angiologia", "Cardiologia", "Cardiologia"),
    peso = c(40, 20, 8, 4, 4, 8, 10, 6),
    stringsAsFactors = FALSE
  )

  # Um caso proposital de codigo inconsistente (corrigido pelo de-para TUSS
  # de exemplo do faturamento): bloqueio registrado com 30912105.
  idx_proc <- sorteio(seq_len(nrow(procedimentos)), procedimentos$peso)

  # 2. Status e datas

  status <- sorteio(c("Executada", "Agendado", "Bloqueada"), c(0.9, 0.06, 0.04))

  data_proc <- as.Date("2026-01-02") + sort(sample(0:290, n, replace = TRUE))
  data_proc[status == "Agendado"] <- as.Date("2026-10-20") + sample(0:10, sum(status == "Agendado"), TRUE)

  hora <- sprintf("%02d:%02d", sample(7:19, n, TRUE), sample(c(0, 15, 30, 45), n, TRUE))
  duracao <- as.character(sample(c(30, 45, 60, 70, 90, 120, 150), n, TRUE, prob = c(5, 10, 25, 20, 20, 15, 5)))

  antecedencia <- pmax(0L, round(stats::rexp(n, 1 / 25)))
  data_agendamento <- format(data_proc - antecedencia, "%d/%m/%Y 09:00")
  data_agendamento[sample(n, 3)] <- ""

  # 3. Pessoas ficticias

  # Rotulos neutros, sem nomes de pessoa: "MEDICO FICTICIO A (CRM 123456)"
  medicos <- sprintf("MEDICO FICTICIO %s (CRM %d)", setdiff(LETTERS, "E")[1:12], sample(100000:999999, 12))

  # Mesma pessoa com grafia diferente (unificada pelo CRM na Gold)
  grafia_alternativa <- sub("MEDICO FICTICIO", "Medico Ficticio", medicos[1], fixed = TRUE)

  cirurgiao <- sorteio(medicos, rev(seq_along(medicos))^1.5)
  cirurgiao[sample(which(cirurgiao == medicos[1]), 3)] <- grafia_alternativa

  paciente <- sprintf("PACIENTE FICTICIO %04d", seq_len(n))

  # 4. Demais campos

  carater <- sorteio(c("Eletiva", "Urgência", "Emergência", ""), c(0.6, 0.28, 0.02, 0.1))
  classif_desc <- sorteio(c("Habitual", "Encaixe"), c(0.6, 0.4))
  classif_cod <- ifelse(classif_desc == "Habitual", "1", "2")
  lado <- sorteio(c("Não se aplica", "Direito", "Esquerdo", "Bilateral (ambos)", ""), c(0.45, 0.15, 0.1, 0.05, 0.25))
  convenio <- sorteio(c("OPERADORA ALFA", "Operadora Beta", "OPERADORA GAMA S/A", "PARTICULAR", "SUS"),
                      c(0.35, 0.25, 0.15, 0.1, 0.15))
  setor <- sorteio(c("UTI Adulto - Leito %d", "Internacao Cirurgica - Leito %d", "Day Clinic - Leito %d",
                     "Internacao Clinica/Pediatrica - Leito %d", "Pronto-Socorro Adulto", "Hemodinamica - Sala 1"),
                   c(0.2, 0.2, 0.25, 0.15, 0.1, 0.1))
  setor <- ifelse(grepl("%d", setor, fixed = TRUE), sprintf(setor, sample(1:40, n, TRUE)), setor)
  idade_anos <- pmin(95L, pmax(1L, round(stats::rnorm(n, 64, 14))))
  idade <- sprintf("%da %dm %dd", idade_anos, sample(0:11, n, TRUE), sample(0:29, n, TRUE))
  idade[sample(n, 2)] <- ""
  sexo <- sorteio(c("Masculino", "Feminino"), c(0.58, 0.42))
  material <- sorteio(c("Com Material Especial", "Sem Material Especial", ""), c(0.4, 0.5, 0.1))

  codigo <- procedimentos$codigo[idx_proc]
  texto_proc <- procedimentos$texto[idx_proc]

  # Bloqueio de nervo com codigo trocado em 2 agendamentos (para o de-para TUSS)
  bloqueio_nervo <- which(texto_proc == "BLOQUEIO DE NERVO PERIFERICO" & status == "Executada")
  codigo[utils::head(bloqueio_nervo, 2)] <- "30912105"

  procedimento_tuss <- paste0(codigo, " - ", texto_proc)

  # Executados sem codigo no export (corrigidos pela referencia de ajustes)
  sem_codigo <- sample(which(status == "Executada" & !texto_proc %in% "CATETERISMO CARDIACO HISTORICO"), 4)
  procedimento_tuss[sem_codigo] <- ""

  # Bloqueios de agenda: sem procedimento, carater, classificacao ou atendimento
  b <- status == "Bloqueada"
  texto_proc[b] <- ""
  procedimento_tuss[b] <- ""
  carater[b] <- ""
  classif_desc[b] <- ""
  classif_cod[b] <- ""
  lado[b] <- ""
  paciente[b] <- ""

  sequencia <- as.character(800000L + sample(10000:99999, n))
  atendimento <- ifelse(b, "", as.character(5000000L + seq_len(n)))

  # 5. Montar o export no layout do contrato (94 campos, homonimos repetidos)

  campos <- campos_tasy_contrato()
  cabecalho <- sub("__dup1$", "", campos)

  dados <- as.data.frame(
    stats::setNames(replicate(length(campos), rep("", n), simplify = FALSE), campos),
    check.names = FALSE, stringsAsFactors = FALSE
  )

  preencher <- list(
    "Status" = ifelse(status == "Executada", "Executado", ""),
    "Data" = format(data_proc, "%d/%m/%Y"),
    "Início" = hora,
    "Duração" = duracao,
    "Sala" = "Sala 1",
    "Paciente" = paciente,
    "Procedimento" = texto_proc,
    "Atendimento" = atendimento,
    "Status da agenda" = status,
    "Lado" = lado,
    "Cirurgião" = ifelse(b, "", cirurgiao),
    "Convênio" = ifelse(b, "", convenio),
    "Classificação da agenda" = classif_cod,
    "Classificação da agenda__dup1" = classif_desc,
    "Idade" = ifelse(b, "", idade),
    "Caráter" = carater,
    "Sexo" = ifelse(b, "", sexo),
    "Especialidades do cirurgião" = ifelse(b, "", procedimentos$especialidade[idx_proc]),
    "Data de agendamento" = data_agendamento,
    "Sequência interna" = sequencia,
    "Setor / Unidade" = ifelse(b, "", setor),
    "Procedimento TUSS" = procedimento_tuss,
    "Tempo do procedimento" = duracao,
    "Tipo de classificação" = ifelse(b, "", material)
  )

  for (campo in names(preencher)) dados[[campo]] <- preencher[[campo]]

  # 6. Duas extracoes sobrepostas

  ordem <- order(data_proc)
  dados <- dados[ordem, , drop = FALSE]

  corte1 <- round(n * 0.85)
  inicio2 <- round(n * 0.65)

  ext1 <- dados[seq_len(corte1), , drop = FALSE]
  ext2 <- dados[inicio2:n, , drop = FALSE]

  # Na 1a extracao, alguns executados ainda estavam "Agendado" (status avanca na 2a).
  # Somente registros com codigo TUSS, para os campos derivados nao divergirem.
  sobrepostos <- which(ext1[["Sequência interna"]] %in% ext2[["Sequência interna"]] &
                         ext1[["Status da agenda"]] == "Executada" &
                         nzchar(ext1[["Procedimento TUSS"]]))
  avanca <- utils::head(sobrepostos, 5)
  ext1[["Status da agenda"]][avanca] <- "Agendado"
  ext1[["Status"]][avanca] <- ""

  gravar_export <- function(d, arquivo) {
    texto <- c(
      paste(cabecalho, collapse = "\t"),
      apply(d, 1L, function(l) paste(l, collapse = "\t"))
    )
    writeLines(enc2utf8(texto), arquivo, useBytes = TRUE)
    arquivo
  }

  a1 <- gravar_export(ext1, file.path(seguro, "dados", "brutos", "export_agenda_1.txt"))
  a2 <- gravar_export(ext2, file.path(seguro, "dados", "brutos", "export_agenda_2.txt"))

  utils::write.csv(
    data.frame(
      id_extracao = unname(tools::md5sum(c(a1, a2))),
      arquivo = basename(c(a1, a2))
    ),
    file.path(seguro, "extracoes.csv"), row.names = FALSE
  )

  # 7. Referencias controladas (cada uma com hash aprovado .sha256)

  aprovar <- function(arquivo) {
    writeLines(digest::digest(file = arquivo, algo = "sha256"), paste0(arquivo, ".sha256"))
  }

  ref <- file.path(seguro, "referencias_controladas")

  ajustes <- data.frame(
    sequencia_interna = sequencia[sem_codigo],
    campo_homologado = "codigo_tuss_homologado",
    valor_informado = procedimentos$codigo[idx_proc][sem_codigo],
    origem_decisao = "REVISAO_FICTICIA",
    data_informacao = "2026-10-15",
    situacao = "REAUDITADO_DQ_PENDENTE_HOMOLOGACAO_FINAL"
  )
  utils::write.csv(ajustes, file.path(ref, "ajustes_tuss.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  aprovar(file.path(ref, "ajustes_tuss.csv"))

  catalogo <- jsonlite::fromJSON(catalogo_arquivo, simplifyVector = FALSE)
  ids <- vapply(catalogo, function(x) as.character(x$id), character(1))
  descricao_oficial <- catalogo[[match("30911079", ids)]]$display_name

  utils::write.csv(data.frame(
    procedimento = "CATETERISMO CARDIACO HISTORICO",
    codigo_tuss = "30911079",
    descricao_excecao = "CATETERISMO CARDIACO E OU D COM CINEANGIOCORONARIOGRAFIA (GRAFIA HISTORICA)",
    descricao_catalogo_json = descricao_oficial,
    prioridade = "REGULAR",
    motivo_revisao = "REVISAO_REGULAR",
    status_final = "CONFERIDO_AGUARDA_REGISTRO_FORMAL",
    status_evidencia_formal = "PENDENTE_DATA_RESPONSAVEL_PARECER",
    motivo_preservacao = "COMPATIBILIDADE_SILVER_HISTORICA"
  ), file.path(ref, "excecao_descricao_tuss.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  aprovar(file.path(ref, "excecao_descricao_tuss.csv"))

  # Um atendimento corrigido: encaixe executado com codigo, presente na 1a extracao
  candidatos <- which(
    status == "Executada" & classif_desc == "Encaixe" & nzchar(procedimento_tuss) &
      sequencia %in% ext1[["Sequência interna"]] & !sequencia %in% ext1[["Sequência interna"]][avanca]
  )
  alvo <- candidatos[1]

  utils::write.csv(data.frame(
    sequencia_interna = sequencia[alvo],
    campo_homologado = "atendimento_homologado",
    valor_informado = as.character(9000000L + alvo),
    origem_decisao = "REVISAO_FICTICIA",
    data_informacao = "2026-10-15",
    situacao = "REAUDITADO_DQ_PENDENTE_HOMOLOGACAO_FINAL"
  ), file.path(ref, "ajuste_atendimento.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  aprovar(file.path(ref, "ajuste_atendimento.csv"))

  # 8. Segredo local de pseudonimizacao

  writeLines(
    digest::digest(paste(Sys.time(), stats::runif(1), Sys.getpid()), algo = "sha256", serialize = FALSE),
    file.path(seguro, "segredos", "sal_pseudonimo.txt")
  )

  cat("\nDADOS SINTETICOS GERADOS\n\n")
  cat("Pasta:", normalizePath(seguro, winslash = "/"), "\n")
  cat("Extracao 1:", nrow(ext1), "agendamentos\n")
  cat("Extracao 2:", nrow(ext2), "agendamentos (", sum(!ext2[["Sequência interna"]] %in% ext1[["Sequência interna"]]), "novos )\n")

  invisible(seguro)
}

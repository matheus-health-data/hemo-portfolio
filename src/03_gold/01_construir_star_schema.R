
# STAR SCHEMA DA HEMODINAMICA PARA O POWER BI
#
# Entrada: Silver de 111 colunas em memoria (pipeline 07).
# Grao da fato: 1 linha por agendamento (nao equivale a paciente).
#
# Alinhamento semantico:
# - Procedimento: TUSS-22 (chave = codigo TUSS, nao o texto do Tasy).
# - Carater: TUSS-23.
# - Status: HL7 FHIR R4 Appointment.status; bloqueios como Slot.status.
#
# PROTECAO DE DADOS:
# - Nao entram: nome, prontuario, atendimento, data de nascimento,
#   alergias, observacoes, leito, idade exata, Sequencia interna.
# - Profissionais por pseudonimo estavel (HMAC-SHA256 com segredo local).
# - Correspondencias pseudonimo/nome e id/Sequencia interna ficam
#   somente na pasta restrita, fora do Power BI.
#
# De-para TUSS do faturamento (referencias_internas/): aplicado somente
# na Gold. A Silver preserva os codigos historicos (compatibilidade).
#
# construir_star_schema(): somente memoria.
# gravar_star_schema(): Parquet em pasta nova e versionada.

normalizar_procedimento <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  x <- tolower(iconv(x, from = "", to = "ASCII//TRANSLIT", sub = ""))
  # Aspas variam entre formatos de export (ex.: "Shunts" no CSV)
  x <- gsub("\"", "", x, fixed = TRUE)
  trimws(gsub("[[:space:]]+", " ", x))
}

# Profissionais: o Tasy grava "Nome Sobrenome (CRM 123456)".

registro_conselho <- function(x) {
  x <- trimws(as.character(x))
  sufixo <- rep(NA_character_, length(x))
  tem <- !is.na(x) & grepl("[(][^()]+[)]$", x)
  achado <- regmatches(x[tem], regexpr("[(][^()]+[)]$", x[tem]))
  sufixo[tem] <- toupper(trimws(gsub("[[:space:]]+", " ", substr(achado, 2L, nchar(achado) - 1L))))
  sufixo
}

nome_sem_registro <- function(x) {
  x <- trimws(as.character(x))
  trimws(sub("[(][^()]+[)]$", "", x))
}

identidade_profissional <- function(x) {
  reg <- registro_conselho(x)
  nome <- tolower(iconv(nome_sem_registro(x), from = "", to = "ASCII//TRANSLIT", sub = ""))
  ifelse(
    is.na(x) | !nzchar(trimws(x)), NA_character_,
    ifelse(!is.na(reg), paste0("REGISTRO:", reg), paste0("NOME:", gsub("[[:space:]]+", " ", nome)))
  )
}

# Nome de exibicao: somente as iniciais maiusculas de cada componente do
# nome, sem ponto; particulas (de, da, do, das, dos, e) nao viram inicial.
# Nenhum componente do nome aparece por extenso.
# Ex.: "MEDICO FICTICIO DE TESTE (CRM 123456)" -> "M F T".

nome_exibicao_profissional <- function(x) {
  particulas <- c("de", "da", "do", "das", "dos", "e", "di", "del", "du")
  vapply(
    nome_sem_registro(x),
    function(nome) {
      partes <- strsplit(nome, "[[:space:]]+")[[1]]
      partes <- partes[nzchar(partes)]
      if (length(partes) == 0L) return(NA_character_)
      partes <- partes[!(tolower(partes) %in% particulas)]
      paste(toupper(substr(partes, 1L, 1L)), collapse = " ")
    },
    character(1),
    USE.NAMES = FALSE
  )
}

ler_depara_tuss <- function(arquivo) {

  if (!is.character(arquivo) || length(arquivo) != 1L || !file.exists(arquivo)) {
    stop("De-para TUSS nao encontrado.", call. = FALSE)
  }

  dp <- utils::read.csv(
    arquivo, colClasses = "character", check.names = FALSE,
    stringsAsFactors = FALSE, na.strings = NULL, fileEncoding = "UTF-8"
  )

  campos <- c(
    "procedimento_tasy", "codigo_tuss_origem", "decisao", "codigo_tuss_destino",
    "agendamentos", "justificativa", "responsavel", "data_decisao",
    "origem_decisao", "situacao"
  )

  if (!identical(names(dp), campos) || nrow(dp) == 0L) {
    stop("Estrutura do de-para TUSS inesperada.", call. = FALSE)
  }

  obrigatorios <- setdiff(campos, "agendamentos")

  if (!all(vapply(dp[obrigatorios], function(x) all(nzchar(trimws(x))), logical(1)))) {
    stop("De-para TUSS com campos vazios.", call. = FALSE)
  }

  if (
    !all(dp$decisao %in% c("MANTER", "CORRIGIR")) ||
    !all(grepl("^[0-9]{8}$", c(dp$codigo_tuss_origem, dp$codigo_tuss_destino))) ||
    !all(dp$codigo_tuss_destino[dp$decisao == "MANTER"] ==
           dp$codigo_tuss_origem[dp$decisao == "MANTER"]) ||
    any(dp$codigo_tuss_destino[dp$decisao == "CORRIGIR"] ==
          dp$codigo_tuss_origem[dp$decisao == "CORRIGIR"]) ||
    !all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", dp$data_decisao))
  ) {
    stop("Regras do de-para TUSS inconsistentes.", call. = FALSE)
  }

  if (anyDuplicated(paste(normalizar_procedimento(dp$procedimento_tasy), dp$codigo_tuss_origem)) != 0L) {
    stop("De-para TUSS com regra duplicada.", call. = FALSE)
  }

  dp
}

construir_star_schema <- function(
  silver,
  sal,
  arquivo_catalogo_tuss22,
  arquivo_depara_tuss = NULL,
  exibir_nome_profissional = FALSE
) {

  # exibir_nome_profissional = TRUE: visao de GESTAO (nominal, opcional). O nome do cirurgiao entra somente em dim_profissional;
  # o pseudonimo e mantido. A gravacao vai para caminhos$gold_gestao,
  # separada da Gold pseudonimizada, e exige acesso restrito no Power BI.

  if (!is.logical(exibir_nome_profissional) || length(exibir_nome_profissional) != 1L ||
      is.na(exibir_nome_profissional)) {
    stop("exibir_nome_profissional deve ser TRUE ou FALSE.", call. = FALSE)
  }

  # 1. Validar entrada

  campos <- c(
    "Sequência interna", "Data", "Início", "Duração", "Procedimento",
    "Tempo do procedimento", "Data de agendamento",
    "Status da agenda", "Cirurgião", "Especialidades do cirurgião",
    "Setor / Unidade", "Idade", "Sexo", "Tipo de classificação",
    "lado_padronizado", "carater_operacional_padronizado",
    "classificacao_agenda_base", "convenio_nome_padronizado",
    "status_convenio_padronizado", "codigo_tuss_candidato",
    "codigo_tuss_homologado",
    "codigo_tuss23_carater", "descricao_tuss23_ref"
  )

  ausentes <- setdiff(campos, names(silver))

  if (!is.data.frame(silver) || length(ausentes) > 0L) {
    stop("Campos ausentes na Silver: ", paste(ausentes, collapse = ", "), call. = FALSE)
  }

  if (
    !is.character(sal) || length(sal) != 1L ||
    is.na(sal) || nchar(sal) < 32L
  ) {
    stop("Segredo de pseudonimizacao invalido.", call. = FALSE)
  }

  if (!requireNamespace("digest", quietly = TRUE)) {
    stop("Pacote digest nao disponivel.", call. = FALSE)
  }

  texto <- function(campo) {
    x <- trimws(as.character(silver[[campo]]))
    x[is.na(x) | x == ""] <- NA_character_
    x
  }

  n <- nrow(silver)

  sequencia <- texto("Sequência interna")

  if (anyNA(sequencia) || anyDuplicated(sequencia) != 0L) {
    stop("Sequencia interna ausente ou duplicada.", call. = FALSE)
  }

  # 2. Datas, horas e duracoes

  data_proc <- as.Date(texto("Data"), format = "%d/%m/%Y")

  if (anyNA(data_proc)) {
    stop("Data do agendamento nao interpretada.", call. = FALSE)
  }

  # O Tasy pode prefixar a hora (ex.: "Agendamento confirmado - 08:30").
  # Usa-se o HH:MM final; qualquer outro formato interrompe.

  inicio_original <- texto("Início")

  if (anyNA(inicio_original) || !all(grepl("(^|[^0-9])[0-9]{2}:[0-9]{2}$", inicio_original))) {
    stop("Hora de inicio fora do padrao HH:MM.", call. = FALSE)
  }

  inicio <- regmatches(
    inicio_original,
    regexpr("[0-9]{2}:[0-9]{2}$", inicio_original)
  )

  inicio_com_prefixo <- sum(inicio != inicio_original)

  hora <- as.integer(substr(inicio, 1L, 2L))
  minuto <- as.integer(substr(inicio, 4L, 5L))

  if (any(hora > 23L | minuto > 59L)) {
    stop("Hora de inicio invalida.", call. = FALSE)
  }

  duracao_texto <- texto("Duração")

  if (anyNA(duracao_texto) || !all(grepl("^[0-9]+$", duracao_texto))) {
    stop("Duracao fora do padrao de minutos inteiros.", call. = FALSE)
  }

  duracao <- as.integer(duracao_texto)

  duracao_igual_tempo <- identical(duracao_texto, texto("Tempo do procedimento"))

  agendado_em <- as.Date(
    substr(texto("Data de agendamento"), 1L, 10L),
    format = "%d/%m/%Y"
  )

  antecedencia <- as.integer(data_proc - agendado_em)

  antecedencia_invalida <- !is.na(antecedencia) & antecedencia < 0L

  antecedencia[antecedencia_invalida] <- NA_integer_

  # 3. Status da agenda (FHIR)

  status_tasy <- texto("Status da agenda")

  mapa_status <- data.frame(
    status_tasy = c("Executada", "Agendado", "Bloqueada"),
    fhir_recurso = c("Appointment", "Appointment", "Slot"),
    fhir_status = c("fulfilled", "booked", "busy-unavailable"),
    eh_procedimento = c(TRUE, TRUE, FALSE),
    stringsAsFactors = FALSE
  )

  if (anyNA(status_tasy) || !all(status_tasy %in% mapa_status$status_tasy)) {
    stop("Status da agenda sem mapeamento FHIR.", call. = FALSE)
  }

  executado <- status_tasy == "Executada"
  agendado <- status_tasy == "Agendado"
  bloqueio <- status_tasy == "Bloqueada"

  # 4. Auxiliar de dimensao com membro "Nao informado"

  nao_informado <- "Não informado"

  dimensao <- function(valores, nome_id, nome_valor, ordem = NULL) {
    v <- ifelse(is.na(valores), nao_informado, valores)
    niveis <- if (is.null(ordem)) sort(unique(v)) else intersect(ordem, unique(v))
    faltantes <- setdiff(unique(v), niveis)
    if (length(faltantes) > 0L) {
      stop("Valores fora da ordem prevista em ", nome_valor, call. = FALSE)
    }
    tabela <- data.frame(seq_along(niveis), niveis, stringsAsFactors = FALSE)
    names(tabela) <- c(nome_id, nome_valor)
    list(tabela = tabela, ids = match(v, niveis))
  }

  # 5. Procedimento (chave = codigo TUSS)

  codigo <- texto("codigo_tuss_homologado")

  if (!all(is.na(codigo) | grepl("^[0-9]{8}$", codigo))) {
    stop("Codigo TUSS final fora do padrao.", call. = FALSE)
  }

  # 5A. De-para TUSS do faturamento

  codigo_silver <- codigo
  revisado <- rep(FALSE, n)
  depara_regras_corrigir <- 0L
  depara_regras_aplicadas <- 0L
  depara_sha256 <- NA_character_

  if (!is.null(arquivo_depara_tuss)) {

    dp <- ler_depara_tuss(arquivo_depara_tuss)
    depara_sha256 <- digest::digest(file = arquivo_depara_tuss, algo = "sha256")

    corrigir <- dp[dp$decisao == "CORRIGIR", , drop = FALSE]
    depara_regras_corrigir <- nrow(corrigir)

    chave_proc <- normalizar_procedimento(texto("Procedimento"))

    for (k in seq_len(nrow(corrigir))) {
      alvo <- !is.na(codigo_silver) &
        codigo_silver == corrigir$codigo_tuss_origem[k] &
        chave_proc == normalizar_procedimento(corrigir$procedimento_tasy[k])
      if (any(alvo & revisado)) {
        stop("Regras do de-para TUSS sobrepostas.", call. = FALSE)
      }
      codigo[alvo] <- corrigir$codigo_tuss_destino[k]
      revisado[alvo] <- TRUE
      depara_regras_aplicadas <- depara_regras_aplicadas + as.integer(any(alvo))
    }
  }

  id_procedimento <- ifelse(is.na(codigo), "SEM_CODIGO", codigo)

  # Descricao e vigencia vem do catalogo oficial TUSS-22, nao da Silver:
  # a Silver preserva grafias historicas (sem acento e excecao) que
  # gerariam mais de uma descricao para o mesmo codigo.

  if (
    !is.character(arquivo_catalogo_tuss22) ||
    length(arquivo_catalogo_tuss22) != 1L ||
    !file.exists(arquivo_catalogo_tuss22)
  ) {
    stop("Catalogo TUSS-22 nao encontrado.", call. = FALSE)
  }

  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Pacote jsonlite nao disponivel.", call. = FALSE)
  }

  catalogo <- jsonlite::fromJSON(arquivo_catalogo_tuss22, simplifyVector = FALSE)

  extra <- function(x, nome) {
    v <- x$extras[[nome]]
    if (is.null(v) || identical(v, "-") || !nzchar(v)) NA_character_ else as.character(v)
  }

  ref22 <- data.frame(
    id_procedimento = vapply(catalogo, function(x) as.character(x$id), character(1)),
    # Catalogo ANS traz espacos duplicados e finais; normalizar so espacos.
    descricao_ans = gsub(
      "[[:space:]]+", " ",
      trimws(vapply(catalogo, function(x) as.character(x$display_name), character(1)))
    ),
    inicio_vigencia = as.Date(vapply(catalogo, extra, character(1), nome = "inicio_vigencia")),
    fim_vigencia = as.Date(vapply(catalogo, extra, character(1), nome = "fim_vigencia")),
    stringsAsFactors = FALSE
  )

  if (anyDuplicated(ref22$id_procedimento) != 0L) {
    stop("Catalogo TUSS-22 com codigos duplicados.", call. = FALSE)
  }

  codigos_usados <- sort(unique(codigo[!is.na(codigo)]))

  if (!all(codigos_usados %in% ref22$id_procedimento)) {
    stop("Codigo TUSS ausente no catalogo TUSS-22.", call. = FALSE)
  }

  capitulos <- c(
    "1" = "Procedimentos gerais",
    "2" = "Procedimentos clínicos ambulatoriais e hospitalares",
    "3" = "Procedimentos cirúrgicos e invasivos",
    "4" = "Procedimentos diagnósticos e terapêuticos"
  )

  dim_procedimento <- ref22[match(codigos_usados, ref22$id_procedimento), ]

  if (any(is.na(codigo))) {
    dim_procedimento <- rbind(
      dim_procedimento,
      data.frame(
        id_procedimento = "SEM_CODIGO",
        descricao_ans = "Sem código TUSS",
        inicio_vigencia = as.Date(NA),
        fim_vigencia = as.Date(NA),
        stringsAsFactors = FALSE
      )
    )
  }

  descricao_silver <- if ("descricao_tuss_ans_ref" %in% names(silver)) {
    gsub("[[:space:]]+", " ", texto("descricao_tuss_ans_ref"))
  } else {
    rep(NA_character_, n)
  }

  # Divergencia medida contra o codigo da Silver (antes do de-para)

  descricao_oficial <- ref22$descricao_ans[match(codigo_silver, ref22$id_procedimento)]

  codigos_descricao_divergente <- length(unique(codigo_silver[
    !is.na(codigo_silver) & !is.na(descricao_silver) &
      !is.na(descricao_oficial) & descricao_silver != descricao_oficial
  ]))

  primeiro <- substr(dim_procedimento$id_procedimento, 1L, 1L)

  dim_procedimento$capitulo_tuss <- ifelse(
    dim_procedimento$id_procedimento == "SEM_CODIGO",
    nao_informado,
    unname(capitulos[primeiro])
  )

  dim_procedimento$terminologia <- ifelse(
    dim_procedimento$id_procedimento == "SEM_CODIGO", NA_character_, "TUSS-22"
  )

  rownames(dim_procedimento) <- NULL

  origem_tuss <- ifelse(
    revisado, "Revisão faturamento",
    ifelse(
      !is.na(texto("codigo_tuss_candidato")), "Extraído do Tasy",
      ifelse(!is.na(codigo), "Correção reauditada", "Sem código")
    )
  )

  # 6. Carater (TUSS-23)

  carater <- texto("carater_operacional_padronizado")

  dc <- dimensao(
    carater, "id_carater", "carater",
    ordem = c("Eletivo", "Urgência", "Emergência", nao_informado)
  )

  ref23 <- unique(data.frame(
    carater = ifelse(is.na(carater), nao_informado, carater),
    codigo_tuss23 = texto("codigo_tuss23_carater"),
    descricao_tuss23 = texto("descricao_tuss23_ref"),
    stringsAsFactors = FALSE
  ))

  if (anyDuplicated(ref23$carater) != 0L) {
    stop("Carater com mais de um codigo TUSS-23.", call. = FALSE)
  }

  dim_carater <- merge(dc$tabela, ref23, by = "carater", all.x = TRUE, sort = FALSE)
  dim_carater <- dim_carater[order(dim_carater$id_carater), c("id_carater", "carater", "codigo_tuss23", "descricao_tuss23")]
  rownames(dim_carater) <- NULL

  # 7. Convenio

  convenio <- texto("convenio_nome_padronizado")
  status_conv <- texto("status_convenio_padronizado")

  conv_unicos <- unique(data.frame(convenio = convenio, status_mapeamento = status_conv, stringsAsFactors = FALSE))

  if (anyNA(conv_unicos) || anyDuplicated(conv_unicos$convenio) != 0L) {
    stop("Convenio ausente ou com mais de um status.", call. = FALSE)
  }

  conv_unicos <- conv_unicos[order(conv_unicos$convenio), ]
  dim_convenio <- data.frame(
    id_convenio = seq_len(nrow(conv_unicos)),
    convenio = conv_unicos$convenio,
    status_mapeamento = conv_unicos$status_mapeamento,
    stringsAsFactors = FALSE
  )

  id_convenio <- match(convenio, dim_convenio$convenio)

  # 8. Lateralidade, especialidade, tipo de agenda

  dl <- dimensao(
    texto("lado_padronizado"), "id_lateralidade", "lateralidade",
    ordem = c("Direito", "Esquerdo", "Bilateral", "Não se aplica", nao_informado)
  )

  de <- dimensao(texto("Especialidades do cirurgião"), "id_especialidade", "especialidade")

  # 9. Setor de origem (somente grupo, sem leito)

  setor <- texto("Setor / Unidade")

  grupos_setor <- c(
    "^UTI Adulto" = "UTI Adulto",
    "^UTI Pedi" = "UTI Pediátrica",
    "^Day Clinic" = "Day Clinic",
    "^Internacao Cirurgica" = "Internação Cirúrgica",
    "^Internacao Clinica" = "Internação Clínica/Pediátrica",
    "^Centro Cirurgico|^RPA" = "Centro Cirúrgico/RPA",
    "^Pronto-Socorro" = "Pronto-Socorro",
    "^Hemodin" = "Hemodinâmica",
    "^Stand-By" = "Stand-by"
  )

  grupo_setor <- rep(NA_character_, n)

  for (k in seq_along(grupos_setor)) {
    alvo <- is.na(grupo_setor) & !is.na(setor) & grepl(names(grupos_setor)[k], setor)
    grupo_setor[alvo] <- grupos_setor[[k]]
  }

  if (any(!is.na(setor) & is.na(grupo_setor))) {
    stop("Setor de origem sem grupo previsto.", call. = FALSE)
  }

  ds <- dimensao(grupo_setor, "id_setor_origem", "grupo_setor_origem")

  # 10. Perfil demografico (sexo x faixa etaria)

  idade <- texto("Idade")
  anos <- suppressWarnings(as.integer(sub("^([0-9]+)a.*$", "\\1", idade)))
  anos[!grepl("^[0-9]+a", ifelse(is.na(idade), "", idade))] <- NA_integer_

  faixas <- c("0 a 17", "18 a 39", "40 a 59", "60 a 79", "80 ou mais")

  faixa <- as.character(cut(
    anos, breaks = c(-Inf, 17, 39, 59, 79, Inf), labels = faixas
  ))

  sexo <- texto("Sexo")

  perfil_chave <- paste(
    ifelse(is.na(sexo), nao_informado, sexo),
    ifelse(is.na(faixa), nao_informado, faixa),
    sep = " | "
  )

  perfis <- expand.grid(
    faixa_etaria = c(faixas, nao_informado),
    sexo = sort(unique(ifelse(is.na(sexo), nao_informado, sexo))),
    stringsAsFactors = FALSE
  )

  perfis <- perfis[paste(perfis$sexo, perfis$faixa_etaria, sep = " | ") %in% perfil_chave, ]

  dim_perfil_demografico <- data.frame(
    id_perfil_demografico = seq_len(nrow(perfis)),
    sexo = perfis$sexo,
    faixa_etaria = perfis$faixa_etaria,
    stringsAsFactors = FALSE
  )

  id_perfil <- match(
    perfil_chave,
    paste(dim_perfil_demografico$sexo, dim_perfil_demografico$faixa_etaria, sep = " | ")
  )

  # 11. Profissional
  #
  # Identidade = registro do conselho no fim do nome do Tasy, ex.:
  # "Nome Sobrenome (CRM 123456)". Grafias diferentes da mesma pessoa
  # (maiusculas/acentos) viram um unico profissional. Sem registro, usa-se
  # o nome normalizado. Pseudonimo = HMAC-SHA256 da identidade.

  cirurgiao <- texto("Cirurgião")

  cirurgiao <- trimws(gsub("[[:space:]]+", " ", cirurgiao))

  identidades <- identidade_profissional(cirurgiao)

  pseudonimo_de <- function(x) {
    vapply(
      x,
      function(v) paste0(
        "PROF-",
        toupper(substr(digest::hmac(sal, v, algo = "sha256", serialize = FALSE), 1L, 8L))
      ),
      character(1),
      USE.NAMES = FALSE
    )
  }

  ids_unicos <- sort(unique(identidades[!is.na(identidades)]))
  pseudos <- pseudonimo_de(ids_unicos)

  if (anyDuplicated(pseudos) != 0L) {
    stop("Colisao de pseudonimos.", call. = FALSE)
  }

  # Nome de exibicao (visao de gestao): a partir da primeira grafia de cada
  # identidade; todas as grafias da mesma pessoa geram o mesmo nome.

  grafia <- cirurgiao[!is.na(identidades)][match(ids_unicos, identidades[!is.na(identidades)])]
  exibicao <- nome_exibicao_profissional(grafia)

  # Dois profissionais diferentes com o mesmo nome abreviado: acrescenta o registro
  colidem <- duplicated(exibicao) | duplicated(exibicao, fromLast = TRUE)
  exibicao[colidem] <- paste0(exibicao[colidem], " (", registro_conselho(grafia[colidem]), ")")

  if (anyDuplicated(exibicao) != 0L) {
    stop("Nome de exibicao de profissional ambiguo.", call. = FALSE)
  }

  ordem_prof <- order(pseudos)

  # id_profissional segue a ordem do pseudonimo nos dois modos (estavel).

  dim_profissional <- data.frame(
    id_profissional = c(seq_along(pseudos), length(pseudos) + 1L),
    profissional = c(
      if (exibir_nome_profissional) exibicao[ordem_prof] else pseudos[ordem_prof],
      nao_informado
    ),
    pseudonimo = c(pseudos[ordem_prof], nao_informado),
    papel = c(rep("Cirurgião", length(pseudos)), nao_informado),
    stringsAsFactors = FALSE
  )

  id_profissional <- ifelse(
    is.na(identidades),
    nrow(dim_profissional),
    match(pseudonimo_de(ifelse(is.na(identidades), "", identidades)), dim_profissional$pseudonimo)
  )

  nomes_prof <- sort(unique(cirurgiao[!is.na(cirurgiao)]))

  restrito_profissional <- data.frame(
    profissional = pseudonimo_de(identidades[match(nomes_prof, cirurgiao)]),
    nome = nomes_prof,
    nome_exibicao = exibicao[match(identidades[match(nomes_prof, cirurgiao)], ids_unicos)],
    stringsAsFactors = FALSE
  )
  restrito_profissional <- restrito_profissional[order(restrito_profissional$profissional), ]
  rownames(restrito_profissional) <- NULL

  profissionais_grafias_unificadas <- length(nomes_prof) - length(ids_unicos)
  profissionais_nome_com_registro <- sum(colidem)

  # 12. Data e hora

  datas <- seq(
    as.Date(paste0(format(min(data_proc), "%Y"), "-01-01")),
    as.Date(paste0(format(max(data_proc), "%Y"), "-12-31")),
    by = "day"
  )

  nomes_mes <- c("janeiro", "fevereiro", "março", "abril", "maio", "junho",
                 "julho", "agosto", "setembro", "outubro", "novembro", "dezembro")
  nomes_dia <- c("segunda-feira", "terça-feira", "quarta-feira", "quinta-feira",
                 "sexta-feira", "sábado", "domingo")

  dia_semana <- as.integer(format(datas, "%u"))
  mes <- as.integer(format(datas, "%m"))

  dim_data <- data.frame(
    id_data = as.integer(format(datas, "%Y%m%d")),
    data = datas,
    ano = as.integer(format(datas, "%Y")),
    trimestre = (mes - 1L) %/% 3L + 1L,
    mes = mes,
    nome_mes = nomes_mes[mes],
    ano_mes = format(datas, "%Y-%m"),
    dia = as.integer(format(datas, "%d")),
    dia_semana = dia_semana,
    nome_dia_semana = nomes_dia[dia_semana],
    semana_iso = as.integer(format(datas, "%V")),
    fim_de_semana = dia_semana >= 6L,
    stringsAsFactors = FALSE
  )

  # Periodo com dados: do primeiro agendamento ate o ultimo dia com
  # procedimento executado. O calendario continua com o ano inteiro
  # (exigencia das funcoes de inteligencia de tempo); a coluna serve de
  # filtro para segmentacoes de data no Power BI.

  primeiro_dia_dados <- min(data_proc)
  ultimo_dia_executado <- if (any(executado)) max(data_proc[executado]) else max(data_proc)

  dim_data$periodo_com_dados <- dim_data$data >= primeiro_dia_dados &
    dim_data$data <= ultimo_dia_executado

  dim_hora <- data.frame(
    id_hora = 0:23,
    hora = sprintf("%02d:00", 0:23),
    periodo = ifelse(0:23 < 6L, "Madrugada",
              ifelse(0:23 < 12L, "Manhã",
              ifelse(0:23 < 18L, "Tarde", "Noite"))),
    horario_comercial = 0:23 >= 7L & 0:23 < 19L,
    stringsAsFactors = FALSE
  )

  # Ordem de exibicao do periodo no Power BI (Classificar por coluna)
  dim_hora$ordem_periodo <- match(
    dim_hora$periodo,
    c("Madrugada", "Manhã", "Tarde", "Noite")
  )

  dim_status_agenda <- data.frame(
    id_status_agenda = seq_len(nrow(mapa_status)),
    mapa_status,
    stringsAsFactors = FALSE
  )

  # 13. Fato

  ordem <- order(data_proc, hora, minuto, sequencia)

  id_agendamento <- integer(n)
  id_agendamento[ordem] <- seq_len(n)

  extracao <- if ("id_extracao" %in% names(silver)) {
    texto("id_extracao")
  } else {
    rep(NA_character_, n)
  }

  tipo_agenda <- texto("classificacao_agenda_base")
  material <- texto("Tipo de classificação")

  fato_agendamento <- data.frame(
    id_agendamento = id_agendamento,
    id_data = as.integer(format(data_proc, "%Y%m%d")),
    id_hora = hora,
    hora_inicio = inicio,
    id_procedimento = id_procedimento,
    id_carater = dc$ids,
    id_convenio = id_convenio,
    id_status_agenda = match(status_tasy, dim_status_agenda$status_tasy),
    id_lateralidade = dl$ids,
    id_especialidade = de$ids,
    id_setor_origem = ds$ids,
    id_perfil_demografico = id_perfil,
    id_profissional = as.integer(id_profissional),
    tipo_agenda = ifelse(is.na(tipo_agenda), nao_informado, tipo_agenda),
    material_especial = ifelse(is.na(material), nao_informado, material),
    origem_codigo_tuss = origem_tuss,
    id_extracao = extracao,
    qtde_agendamentos = 1L,
    qtde_executados = as.integer(executado),
    qtde_agendados = as.integer(agendado),
    qtde_bloqueios = as.integer(bloqueio),
    duracao_procedimento_min = ifelse(executado, duracao, 0L),
    duracao_prevista_min = ifelse(agendado, duracao, 0L),
    duracao_bloqueio_min = ifelse(bloqueio, duracao, 0L),
    antecedencia_agendamento_dias = antecedencia,
    stringsAsFactors = FALSE
  )

  fato_agendamento <- fato_agendamento[order(fato_agendamento$id_agendamento), ]
  rownames(fato_agendamento) <- NULL

  restrito_agendamento <- data.frame(
    id_agendamento = id_agendamento,
    sequencia_interna = sequencia,
    stringsAsFactors = FALSE
  )
  restrito_agendamento <- restrito_agendamento[order(restrito_agendamento$id_agendamento), ]
  rownames(restrito_agendamento) <- NULL

  dimensoes <- list(
    dim_data = dim_data,
    dim_hora = dim_hora,
    dim_procedimento = dim_procedimento,
    dim_carater = dim_carater,
    dim_convenio = dim_convenio,
    dim_status_agenda = dim_status_agenda,
    dim_lateralidade = dl$tabela,
    dim_especialidade = de$tabela,
    dim_setor_origem = ds$tabela,
    dim_perfil_demografico = dim_perfil_demografico,
    dim_profissional = dim_profissional
  )

  # 14. Validar integridade referencial e medidas

  for (nome in names(dimensoes)) {
    chave <- names(dimensoes[[nome]])[1L]
    if (anyDuplicated(dimensoes[[nome]][[chave]]) != 0L) {
      stop("Chave duplicada em ", nome, call. = FALSE)
    }
    if (!chave %in% names(fato_agendamento)) {
      stop("Fato sem chave para ", nome, call. = FALSE)
    }
    if (anyNA(fato_agendamento[[chave]]) ||
        !all(fato_agendamento[[chave]] %in% dimensoes[[nome]][[chave]])) {
      stop("Chave orfa na fato: ", chave, call. = FALSE)
    }
  }

  stopifnot(
    nrow(fato_agendamento) == n,
    anyDuplicated(fato_agendamento$id_agendamento) == 0L,
    sum(fato_agendamento$qtde_executados + fato_agendamento$qtde_agendados +
        fato_agendamento$qtde_bloqueios) == n,
    sum(fato_agendamento$duracao_procedimento_min + fato_agendamento$duracao_prevista_min +
        fato_agendamento$duracao_bloqueio_min) == sum(duracao)
  )

  colunas_proibidas <- c(
    "Paciente", "Prontuário", "Atendimento", "Data de nascimento",
    "Alergias", "Observação", "Sequência interna", "Cirurgião",
    "Idade", "Setor / Unidade"
  )

  publicas <- c(list(fato_agendamento = fato_agendamento), dimensoes)

  # Texto em branco vira "Não informado" para o Power BI.
  # Datas e numeros permanecem em branco (nao entram em medias).

  publicas <- lapply(publicas, function(t) {
    for (coluna in names(t)[vapply(t, is.character, logical(1))]) {
      vazio <- is.na(t[[coluna]]) | !nzchar(trimws(t[[coluna]]))
      t[[coluna]][vazio] <- nao_informado
    }
    t
  })

  if (any(unlist(lapply(publicas, names)) %in% colunas_proibidas)) {
    stop("Coluna identificavel no modelo publico.", call. = FALSE)
  }

  # Nome completo do Tasy: nunca no modelo publico (nem na visao de gestao).
  # Nome abreviado: somente em dim_profissional[profissional] na visao de gestao.

  todos_textos <- unlist(lapply(publicas, function(t) unlist(t[vapply(t, is.character, logical(1))])))

  if (any(nomes_prof %in% todos_textos)) {
    stop("Nome completo de profissional no modelo publico.", call. = FALSE)
  }

  textos_fora_permitido <- unlist(lapply(names(publicas), function(nome) {
    t <- publicas[[nome]]
    colunas <- names(t)[vapply(t, is.character, logical(1))]
    if (exibir_nome_profissional && nome == "dim_profissional") {
      colunas <- setdiff(colunas, "profissional")
    }
    unlist(t[colunas])
  }))

  if (any(exibicao %in% textos_fora_permitido)) {
    stop("Nome de profissional fora do campo permitido.", call. = FALSE)
  }

  list(
    tabelas = publicas,
    restrito = list(
      correspondencia_profissional = restrito_profissional,
      correspondencia_agendamento = restrito_agendamento
    ),
    controle = list(
      registros = n,
      executados = sum(executado),
      agendados = sum(agendado),
      bloqueios = sum(bloqueio),
      duracao_igual_tempo_procedimento = duracao_igual_tempo,
      inicio_com_prefixo = inicio_com_prefixo,
      extracoes = length(unique(extracao[!is.na(extracao)])),
      antecedencia_negativa = sum(antecedencia_invalida),
      antecedencia_ausente = sum(is.na(antecedencia)),
      sem_faixa_etaria = sum(is.na(faixa)),
      codigos_descricao_silver_divergente_catalogo = codigos_descricao_divergente,
      depara_tuss_sha256 = depara_sha256,
      depara_tuss_regras_corrigir = depara_regras_corrigir,
      depara_tuss_regras_aplicadas = depara_regras_aplicadas,
      depara_tuss_agendamentos_revisados = sum(revisado),
      profissionais = length(ids_unicos),
      profissionais_grafias_unificadas = profissionais_grafias_unificadas,
      profissionais_nome_com_registro = profissionais_nome_com_registro,
      visao = if (exibir_nome_profissional) "GESTAO_COM_NOME_PROFISSIONAL" else "PSEUDONIMIZADA"
    )
  )
}

gravar_star_schema <- function(modelo, caminhos) {

  if (!requireNamespace("arrow", quietly = TRUE)) {
    stop("Pacote arrow nao disponivel.", call. = FALSE)
  }

  if (
    !is.list(modelo) || is.null(modelo$tabelas) || is.null(modelo$restrito)
  ) {
    stop("Modelo invalido. Execute construir_star_schema() antes.", call. = FALSE)
  }

  # Visao de gestao (com nome do profissional) grava em raiz separada
  gestao <- identical(modelo$controle$visao, "GESTAO_COM_NOME_PROFISSIONAL")
  raiz <- if (gestao) "gold_gestao" else "gold"

  for (campo in c(raiz, "gold_restrito")) {
    valor <- caminhos[[campo]]
    if (!is.character(valor) || length(valor) != 1L || !nzchar(valor)) {
      stop(
        "caminhos$", campo, " ausente. Recarregue src/00_ambiente/config.R.",
        call. = FALSE
      )
    }
  }

  carimbo <- format(Sys.time(), "%Y%m%d_%H%M%S")

  pasta_publica <- file.path(caminhos[[raiz]], paste0("powerbi_", carimbo))
  pasta_restrita <- file.path(caminhos$gold_restrito, paste0("powerbi_", carimbo))

  if (dir.exists(pasta_publica) || dir.exists(pasta_restrita)) {
    stop("Pasta de destino ja existe.", call. = FALSE)
  }

  dir.create(pasta_publica, recursive = TRUE)
  dir.create(pasta_restrita, recursive = TRUE)

  gravar <- function(tabelas, pasta) {
    do.call(rbind, lapply(names(tabelas), function(nome) {
      arquivo <- file.path(pasta, paste0(nome, ".parquet"))
      arrow::write_parquet(tabelas[[nome]], arquivo)
      volta <- as.data.frame(arrow::read_parquet(arquivo))
      if (nrow(volta) != nrow(tabelas[[nome]]) || !identical(names(volta), names(tabelas[[nome]]))) {
        stop("Falha na releitura de ", nome, call. = FALSE)
      }
      data.frame(
        tabela = nome,
        linhas = nrow(tabelas[[nome]]),
        colunas = ncol(tabelas[[nome]]),
        sha256 = digest::digest(file = arquivo, algo = "sha256"),
        stringsAsFactors = FALSE
      )
    }))
  }

  manifesto <- gravar(modelo$tabelas, pasta_publica)
  manifesto_restrito <- gravar(modelo$restrito, pasta_restrita)

  utils::write.csv(manifesto, file.path(pasta_publica, "manifesto.csv"), row.names = FALSE)
  utils::write.csv(manifesto_restrito, file.path(pasta_restrita, "manifesto.csv"), row.names = FALSE)

  invisible(list(
    pasta_publica = pasta_publica,
    pasta_restrita = pasta_restrita,
    manifesto = manifesto
  ))
}

imprimir_star_schema <- function(modelo, gravacao = NULL) {

  cat("\nSTAR SCHEMA - HEMODINAMICA\n\n")

  print(
    data.frame(
      tabela = names(modelo$tabelas),
      linhas = vapply(modelo$tabelas, nrow, integer(1)),
      colunas = vapply(modelo$tabelas, ncol, integer(1))
    ),
    row.names = FALSE
  )

  cat("\nCONTROLE\n\n")
  for (k in names(modelo$controle)) cat(k, ":", modelo$controle[[k]], "\n")

  if (!is.null(gravacao)) {
    cat("\nPasta Power BI:", gravacao$pasta_publica, "\n")
    cat("Pasta restrita:", gravacao$pasta_restrita, "\n")
  }

  invisible(modelo)
}

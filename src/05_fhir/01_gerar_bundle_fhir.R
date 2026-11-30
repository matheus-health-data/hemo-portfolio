
# GERACAO DE BUNDLE HL7 FHIR R4 A PARTIR DO MODELO GOLD
#
# Entrada: resultado de construir_star_schema() (src/03_gold).
# Saida: Bundle FHIR R4 (type = collection) como lista R; gravar_bundle_fhir()
#        grava o JSON.
#
# Por que a partir da Gold: herda pseudonimos, codigos TUSS revisados,
# descricoes oficiais, status FHIR e "Não informado" - mesma semantica
# do Power BI.
#
# Mapeamento (ver src/05_fhir/MAPEAMENTO_FHIR.md):
# - Agendamento executado/agendado -> Appointment (+ Encounter; Procedure
#   somente quando executado).
# - Bloqueio de agenda -> Slot (busy-unavailable) + Schedule da sala.
# - Paciente -> Patient SEM identificador, nome ou nascimento (somente sexo);
#   um Patient por agendamento, pois o modelo nao possui chave de paciente.
# - Cirurgiao -> Practitioner com pseudonimo.
# - Convenio -> Organization (operadora) + Coverage.
# - Procedimento -> codigo CBHPM/TUSS-22 (canonical ANS: amb.org.br/cbhpm).
# - Carater -> Encounter.priority com TUSS-23 (fhir.ans.gov.br/tuss-23).
#
# GOVERNANCA: uso com dados reais depende da fase G0 da matriz de
# homologacao. Por isso a funcao exige finalidade = "VALIDACAO_SINTETICA".

sistemas_fhir <- function() {
  list(
    cbhpm = "https://amb.org.br/fhir/CodeSystem/cbhpm",
    tuss23 = "https://fhir.ans.gov.br/CodeSystem/tuss-23",
    act_code = "http://terminology.hl7.org/CodeSystem/v3-ActCode",
    pseudonimo_profissional = "urn:portfolio-hemo:pseudonimo-profissional",
    agendamento = "urn:portfolio-hemo:agendamento"
  )
}

gerar_bundle_fhir <- function(modelo, finalidade, fuso = "-03:00") {

  if (!identical(finalidade, "VALIDACAO_SINTETICA")) {
    stop(
      "Finalidade nao permitida. Dados reais dependem da autorizacao G0.",
      call. = FALSE
    )
  }

  if (!requireNamespace("digest", quietly = TRUE)) {
    stop("Pacote digest nao disponivel.", call. = FALSE)
  }

  t <- modelo$tabelas
  f <- t$fato_agendamento
  s <- sistemas_fhir()

  if (is.null(f) || nrow(f) == 0L) {
    stop("Modelo sem fato_agendamento.", call. = FALSE)
  }

  ni <- "Não informado"

  # UUID deterministico (formato 8-4-4-4-12) para fullUrl urn:uuid
  uuid <- function(...) {
    h <- digest::digest(paste(..., sep = "|"), algo = "sha256", serialize = FALSE)
    paste(substr(h, 1, 8), substr(h, 9, 12), paste0("4", substr(h, 14, 16)),
          paste0("8", substr(h, 18, 20)), substr(h, 21, 32), sep = "-")
  }

  ref <- function(u) list(reference = paste0("urn:uuid:", u))

  junta <- function(chave, tabela) t[[tabela]][match(f[[chave]], t[[tabela]][[chave]]), , drop = FALSE]

  data <- junta("id_data", "dim_data")$data
  status <- junta("id_status_agenda", "dim_status_agenda")
  proc <- junta("id_procedimento", "dim_procedimento")
  carater <- junta("id_carater", "dim_carater")
  convenio <- junta("id_convenio", "dim_convenio")
  setor <- junta("id_setor_origem", "dim_setor_origem")
  perfil <- junta("id_perfil_demografico", "dim_perfil_demografico")
  prof <- junta("id_profissional", "dim_profissional")

  # FHIR usa sempre o pseudonimo, mesmo a partir da visao de gestao
  prof_chave <- if ("pseudonimo" %in% names(prof)) prof$pseudonimo else prof$profissional

  duracao <- f$duracao_procedimento_min + f$duracao_prevista_min + f$duracao_bloqueio_min

  inicio <- as.POSIXct(paste(data, f$hora_inicio), format = "%Y-%m-%d %H:%M", tz = "UTC")
  fim <- inicio + duracao * 60
  instante <- function(x) paste0(format(x, "%Y-%m-%dT%H:%M:00"), fuso)

  genero <- c("Masculino" = "male", "Feminino" = "female")

  classe_encontro <- function(grupo) {
    if (grupo %in% c("UTI Adulto", "UTI Pediátrica", "Internação Cirúrgica", "Internação Clínica/Pediátrica")) {
      list(system = s$act_code, code = "IMP", display = "inpatient encounter")
    } else if (grupo == "Pronto-Socorro") {
      list(system = s$act_code, code = "EMER", display = "emergency")
    } else {
      list(system = s$act_code, code = "AMB", display = "ambulatory")
    }
  }

  # Narrativa gerada (dom-6), somente com dados nao identificaveis
  escapar_xml <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }

  narrativa <- function(recurso) {
    partes <- c(
      recurso$resourceType,
      if (!is.null(recurso$status)) paste("status:", recurso$status),
      if (!is.null(recurso$name)) recurso$name,
      if (!is.null(recurso$code$text)) recurso$code$text,
      if (!is.null(recurso$start)) paste("início:", recurso$start),
      if (!is.null(recurso$gender)) paste("sexo:", recurso$gender)
    )
    list(
      status = "generated",
      div = paste0(
        "<div xmlns=\"http://www.w3.org/1999/xhtml\"><p>",
        escapar_xml(paste(partes, collapse = " | ")),
        "</p></div>"
      )
    )
  }

  entradas <- list()
  adicionar <- function(u, recurso) {
    recurso <- c(recurso["resourceType"], list(text = narrativa(recurso)), recurso[setdiff(names(recurso), "resourceType")])
    entradas[[length(entradas) + 1L]] <<- list(fullUrl = paste0("urn:uuid:", u), resource = recurso)
  }

  # Recursos compartilhados: sala, agenda da sala, profissionais, operadoras

  u_local <- uuid("Location", "sala-hemodinamica")
  adicionar(u_local, list(
    resourceType = "Location", status = "active", name = "Sala de Hemodinâmica"
  ))

  u_agenda <- uuid("Schedule", "sala-hemodinamica")
  adicionar(u_agenda, list(
    resourceType = "Schedule", active = TRUE,
    actor = list(c(ref(u_local), display = "Sala de Hemodinâmica"))
  ))

  u_prof <- list()
  for (p in unique(prof_chave[prof_chave != ni])) {
    u_prof[[p]] <- uuid("Practitioner", p)
    adicionar(u_prof[[p]], list(
      resourceType = "Practitioner",
      identifier = list(list(system = s$pseudonimo_profissional, value = p))
    ))
  }

  u_org <- list()
  for (conv in unique(convenio$convenio[convenio$convenio != ni])) {
    u_org[[conv]] <- uuid("Organization", conv)
    adicionar(u_org[[conv]], list(
      resourceType = "Organization", active = TRUE, name = conv,
      type = list(list(coding = list(list(
        system = "http://terminology.hl7.org/CodeSystem/organization-type",
        code = "pay", display = "Payer"
      ))))
    ))
  }

  # Um conjunto de recursos por agendamento

  for (i in seq_len(nrow(f))) {

    id <- f$id_agendamento[i]
    ident <- list(list(system = s$agendamento, value = as.character(id)))

    if (identical(status$fhir_recurso[i], "Slot")) {
      adicionar(uuid("Slot", id), list(
        resourceType = "Slot", identifier = ident,
        schedule = ref(u_agenda), status = status$fhir_status[i],
        start = instante(inicio[i]), end = instante(fim[i])
      ))
      next
    }

    u_pac <- uuid("Patient", id)
    paciente <- list(resourceType = "Patient")
    g <- unname(genero[perfil$sexo[i]])
    paciente$gender <- if (is.na(g)) "unknown" else g
    adicionar(u_pac, paciente)

    participantes <- list(
      list(actor = ref(u_pac), status = "accepted"),
      list(actor = ref(u_local), status = "accepted")
    )
    tem_prof <- prof_chave[i] != ni
    if (tem_prof) {
      participantes[[3L]] <- list(actor = ref(u_prof[[prof_chave[i]]]), status = "accepted")
    }

    u_apt <- uuid("Appointment", id)
    adicionar(u_apt, list(
      resourceType = "Appointment", identifier = ident,
      status = status$fhir_status[i],
      start = instante(inicio[i]), end = instante(fim[i]),
      minutesDuration = duracao[i],
      participant = participantes
    ))

    executado <- f$qtde_executados[i] == 1L

    u_cov <- NULL
    if (convenio$convenio[i] != ni && !is.null(u_org[[convenio$convenio[i]]])) {
      u_cov <- uuid("Coverage", id)
      adicionar(u_cov, list(
        resourceType = "Coverage", status = "active",
        beneficiary = ref(u_pac),
        payor = list(c(ref(u_org[[convenio$convenio[i]]]), display = convenio$convenio[i]))
      ))
    }

    encontro <- list(
      resourceType = "Encounter", identifier = ident,
      status = if (executado) "finished" else "planned",
      class = classe_encontro(setor$grupo_setor_origem[i]),
      subject = ref(u_pac),
      appointment = list(ref(u_apt)),
      location = list(list(location = ref(u_local)))
    )
    if (carater$codigo_tuss23[i] %in% c("1", "2")) {
      encontro$priority <- list(coding = list(list(
        system = s$tuss23, code = carater$codigo_tuss23[i], display = carater$descricao_tuss23[i]
      )))
    }
    if (executado) {
      encontro$period <- list(start = instante(inicio[i]), end = instante(fim[i]))
    }
    if (tem_prof) {
      encontro$participant <- list(list(individual = ref(u_prof[[prof_chave[i]]])))
    }
    u_enc <- uuid("Encounter", id)
    adicionar(u_enc, encontro)

    if (executado && proc$id_procedimento[i] != "SEM_CODIGO") {
      procedimento <- list(
        resourceType = "Procedure", identifier = ident,
        status = "completed",
        code = list(
          coding = list(list(system = s$cbhpm, code = proc$id_procedimento[i], display = proc$descricao_ans[i])),
          text = proc$descricao_ans[i]
        ),
        subject = ref(u_pac),
        encounter = ref(u_enc),
        performedPeriod = list(start = instante(inicio[i]), end = instante(fim[i]))
      )
      if (tem_prof) {
        procedimento$performer <- list(list(actor = ref(u_prof[[prof_chave[i]]])))
      }
      adicionar(uuid("Procedure", id), procedimento)
    }
  }

  list(
    resourceType = "Bundle",
    type = "collection",
    timestamp = paste0(format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), fuso),
    entry = entradas
  )
}

gravar_bundle_fhir <- function(bundle, arquivo) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Pacote jsonlite nao disponivel.", call. = FALSE)
  }
  if (file.exists(arquivo)) {
    stop("Arquivo ja existe. Nenhum arquivo substituido.", call. = FALSE)
  }
  writeLines(
    jsonlite::toJSON(bundle, auto_unbox = TRUE, pretty = TRUE, digits = NA),
    arquivo, useBytes = TRUE
  )
  invisible(arquivo)
}

resumir_bundle_fhir <- function(bundle) {
  tipos <- vapply(bundle$entry, function(e) e$resource$resourceType, character(1))
  table(tipos)
}

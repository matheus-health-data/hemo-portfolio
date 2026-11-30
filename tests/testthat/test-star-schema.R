
silver_gold <- function() {
  data.frame(
    "Sequência interna" = c("900001", "900002", "900003", "900004", "900005"),
    "Data" = c("05/10/2026", "05/10/2026", "06/10/2026", "07/10/2026", "10/10/2026"),
    "Procedimento" = c("CATE", "Bloqueio De Nervo Periférico", "", "CATE", "ANGIO"),
    "Início" = c("08:30", "13:00", "07:15", "19:40", "10:00"),
    "Duração" = c("90", "120", "60", "45", "30"),
    "Tempo do procedimento" = c("90", "120", "60", "45", "30"),
    "Data de agendamento" = c("01/10/2026 10:00", "05/10/2026 09:00", "", "08/10/2026 08:00", "02/10/2026 07:00"),
    "Status da agenda" = c("Executada", "Executada", "Bloqueada", "Agendado", "Executada"),
    "Cirurgião" = c("MEDICO FICTICIO A", "MEDICO FICTICIO B", NA, "MEDICO FICTICIO A", "MEDICO FICTICIO C"),
    "Especialidades do cirurgião" = c("Cardiologia", "Neurocirurgia", NA, "Cardiologia", "Angiologia"),
    "Setor / Unidade" = c("UTI Adulto - Leito 10", "Day Clinic - Leito 23", "",
                          "Internacao Clinica/Pediatrica - Leito 28", "Pronto-Socorro Adulto"),
    "Idade" = c("67a 3m 2d", "45a 1m 10d", "", "12a", "81a 2m"),
    "Sexo" = c("Masculino", "Feminino", "", "Feminino", "Masculino"),
    "Tipo de classificação" = c("Com Material Especial", "", "", "Sem Material Especial", "Com Material Especial"),
    "lado_padronizado" = c("Não se aplica", "Direito", NA, "Bilateral", "Esquerdo"),
    "carater_operacional_padronizado" = c("Eletivo", "Urgência", NA, "Eletivo", "Emergência"),
    "classificacao_agenda_base" = c("Habitual", "Encaixe", NA, "Habitual", "Eletivo"),
    "convenio_nome_padronizado" = c("Amil", "Cassi", "Verificar Atendimento", "Amil", "Particular"),
    "status_convenio_padronizado" = c(rep("MAPEADO_DEPARA_GESTAO", 2), "VERIFICAR_ATENDIMENTO", rep("MAPEADO_DEPARA_GESTAO", 2)),
    "codigo_tuss_candidato" = c("30911079", "30912105", NA, NA, "40812049"),
    "codigo_tuss_homologado" = c("30911079", "30912105", NA, "30911079", "40812049"),
    "descricao_tuss_ans_ref" = c("Cateterismo cardíaco", "Stent", NA, "Cateterismo cardiaco", "Angiografia"),
    "codigo_tuss23_carater" = c("1", "2", NA, "1", "2"),
    "descricao_tuss23_ref" = c("Eletivo", "Urgência/Emergência", NA, "Eletivo", "Urgência/Emergência"),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

sal_teste <- strrep("a", 64)

construir <- function(silver = silver_gold(), sal = sal_teste, depara = NULL) {
  pular_sem_catalogo()
  amb <- carregar_scripts("src/03_gold", "01_construir_star_schema.R")
  amb$construir_star_schema(silver, sal, catalogo_tuss22(), depara)
}

depara_teste <- function(pasta, linhas = NULL) {
  base <- data.frame(
    procedimento_tasy = c("Bloqueio De Nervo Periferico", "CATE"),
    codigo_tuss_origem = c("30912105", "30911079"),
    decisao = c("CORRIGIR", "MANTER"),
    codigo_tuss_destino = c("31602118", "30911079"),
    agendamentos = c("1", "2"),
    justificativa = "Teste", responsavel = "Teste", data_decisao = "2026-10-29",
    origem_decisao = "Teste", situacao = "DECIDIDO_PENDENTE_HOMOLOGACAO_FORMAL"
  )
  if (!is.null(linhas)) base <- linhas(base)
  f <- file.path(pasta, "depara.csv")
  utils::write.csv(base, f, row.names = FALSE, fileEncoding = "UTF-8")
  f
}

test_that("fato preserva o grao e as medidas", {
  m <- construir()
  f <- m$tabelas$fato_agendamento
  expect_equal(nrow(f), 5L)
  expect_equal(sum(f$qtde_executados), 3L)
  expect_equal(sum(f$qtde_bloqueios), 1L)
  expect_equal(sum(f$duracao_procedimento_min + f$duracao_prevista_min + f$duracao_bloqueio_min), 345L)
})

test_that("todas as chaves da fato existem nas dimensoes", {
  m <- construir()
  f <- m$tabelas$fato_agendamento
  for (nome in setdiff(names(m$tabelas), "fato_agendamento")) {
    chave <- names(m$tabelas[[nome]])[1]
    expect_true(all(f[[chave]] %in% m$tabelas[[nome]][[chave]]), info = nome)
  }
})

test_that("um codigo TUSS gera uma unica linha com a descricao oficial", {
  m <- construir()
  p <- m$tabelas$dim_procedimento
  expect_equal(sum(p$id_procedimento == "30911079"), 1L)
  expect_false(any(grepl("^ | $|  ", p$descricao_ans)))
})

test_that("nenhum dado identificavel no modelo publico", {
  m <- construir()
  valores <- unlist(lapply(m$tabelas, function(t) unlist(t[vapply(t, is.character, TRUE)])))
  expect_false(any(grepl("FICTICIO", valores)))
  expect_false(any(c("900001", "Leito 10", "67a 3m 2d") %in% valores))
  proibidas <- c("Paciente", "Prontuário", "Sequência interna", "Cirurgião", "Idade", "Setor / Unidade")
  expect_false(any(unlist(lapply(m$tabelas, names)) %in% proibidas))
})

test_that("pseudonimo e estavel e depende do segredo", {
  a <- construir()$tabelas$dim_profissional$profissional
  b <- construir()$tabelas$dim_profissional$profissional
  c <- construir(sal = strrep("b", 64))$tabelas$dim_profissional$profissional
  expect_identical(a, b)
  expect_false(identical(a, c))
  expect_true(all(grepl("^PROF-[0-9A-F]{8}$", setdiff(a, "Não informado"))))
})

test_that("antecedencia negativa vira ausente; setor perde o leito", {
  m <- construir()
  expect_equal(m$controle$antecedencia_negativa, 1L)
  expect_true(all(m$tabelas$dim_setor_origem$grupo_setor_origem %in% c(
    "UTI Adulto", "Day Clinic", "Internação Clínica/Pediátrica", "Pronto-Socorro", "Não informado"
  )))
})

test_that("nenhum texto em branco no modelo publico", {
  m <- construir()
  for (nome in names(m$tabelas)) {
    t <- m$tabelas[[nome]]
    for (coluna in names(t)[vapply(t, is.character, logical(1))]) {
      expect_false(any(is.na(t[[coluna]]) | !nzchar(trimws(t[[coluna]]))), info = paste(nome, coluna))
    }
  }
  expect_identical(
    m$tabelas$dim_carater$codigo_tuss23[m$tabelas$dim_carater$carater == "Não informado"],
    "Não informado"
  )
})

test_that("de-para corrige pelo par procedimento + codigo, ignorando acento", {
  tmp <- withr::local_tempdir()
  m <- construir(depara = depara_teste(tmp))
  f <- m$tabelas$fato_agendamento
  expect_equal(sum(f$origem_codigo_tuss == "Revisão faturamento"), 1L)
  expect_true("31602118" %in% f$id_procedimento)
  expect_false("30912105" %in% f$id_procedimento)
  expect_equal(m$controle$depara_tuss_agendamentos_revisados, 1L)
  expect_match(m$controle$depara_tuss_sha256, "^[0-9a-f]{64}$")
  expect_true("31602118" %in% m$tabelas$dim_procedimento$id_procedimento)
})

test_that("de-para sem arquivo nao altera codigos", {
  m <- construir()
  expect_false(any(m$tabelas$fato_agendamento$origem_codigo_tuss == "Revisão faturamento"))
  expect_true(is.na(m$controle$depara_tuss_sha256) || m$controle$depara_tuss_sha256 == "Não informado")
})

test_that("de-para inconsistente e recusado", {
  tmp <- withr::local_tempdir()
  expect_error(
    construir(depara = depara_teste(tmp, function(b) { b$codigo_tuss_destino[2] <- "30912105"; b })),
    "inconsistentes"
  )
  tmp2 <- withr::local_tempdir()
  expect_error(
    construir(depara = depara_teste(tmp2, function(b) rbind(b, b[1, ]))),
    "duplicada"
  )
})

test_that("de-para de exemplo do faturamento e valido e aponta para codigos do catalogo", {
  pular_sem_catalogo()
  f <- arquivo_projeto("referencias_exemplo", "depara_tuss_exemplo.csv")
  testthat::skip_if_not(file.exists(f))
  amb <- carregar_scripts("src/03_gold", "01_construir_star_schema.R")
  dp <- amb$ler_depara_tuss(f)
  ids <- vapply(jsonlite::fromJSON(catalogo_tuss22(), simplifyVector = FALSE), `[[`, "", "id")
  expect_true(all(dp$codigo_tuss_destino %in% ids))
  expect_true(any(dp$decisao == "CORRIGIR") && any(dp$decisao == "MANTER"))
})

test_that("inicio com prefixo do Tasy e id_extracao chegam corretos na fato", {
  s <- silver_gold()
  s[["Início"]][2] <- "Agendamento confirmado - 13:00"
  s$id_extracao <- c(rep("ext1", 3), rep("ext2", 2))
  m <- construir(silver = s)
  f <- m$tabelas$fato_agendamento
  expect_true(all(grepl("^[0-9]{2}:[0-9]{2}$", f$hora_inicio)))
  expect_equal(m$controle$inicio_com_prefixo, 1L)
  expect_equal(m$controle$extracoes, 2L)
  expect_setequal(f$id_extracao, c("ext1", "ext2"))
})

test_that("periodo do dia tem ordem de exibicao unica por periodo", {
  h <- construir()$tabelas$dim_hora
  expect_identical(unique(h$periodo[order(h$ordem_periodo)]), c("Madrugada", "Manhã", "Tarde", "Noite"))
  expect_equal(nrow(unique(h[, c("periodo", "ordem_periodo")])), 4L)
})

construir_gestao <- function() {
  pular_sem_catalogo()
  amb <- carregar_scripts("src/03_gold", "01_construir_star_schema.R")
  amb$construir_star_schema(silver_gold(), sal_teste, catalogo_tuss22(), exibir_nome_profissional = TRUE)
}

test_that("visao de gestao: nome somente em dim_profissional[profissional]", {
  g <- construir_gestao()
  p <- g$tabelas$dim_profissional
  expect_true(all(c("M F A", "M F B", "M F C") %in% p$profissional))
  expect_true(all(grepl("^PROF-|^Não informado$", p$pseudonimo)))
  outros <- unlist(lapply(setdiff(names(g$tabelas), "dim_profissional"), function(n) {
    t <- g$tabelas[[n]]; unlist(t[vapply(t, is.character, TRUE)])
  }))
  expect_false(any(grepl("FICTICIO", c(outros, p$pseudonimo, p$papel))))
  expect_identical(g$controle$visao, "GESTAO_COM_NOME_PROFISSIONAL")
})

test_that("nome de exibicao: somente iniciais, sem nenhum componente por extenso", {
  amb <- carregar_scripts("src/03_gold", "01_construir_star_schema.R")
  expect_identical(
    amb$nome_exibicao_profissional(c(
      "MEDICO FICTICIO DE TESTE (CRM 123456)",
      "Medico Ficticio de Teste (CRM 123456)",
      "PROFISSIONAL EXEMPLO DOS TESTES (CRM 98765)",
      "Profissional Unico"
    )),
    c("M F T", "M F T", "P E T", "P U")
  )
  expect_identical(amb$registro_conselho(c("Nome X (CRM 123456)", "Nome Y (CREFITO  98765)", "Sem registro")),
                   c("CRM 123456", "CREFITO 98765", NA))
})

test_that("mesmo registro com grafias diferentes vira um unico profissional", {
  s <- silver_gold()
  s[["Cirurgião"]] <- c("MEDICO FICTICIO DE TESTE (CRM 123456)", "Medico Ficticio de Teste (CRM 123456)", NA,
                        "MEDICO EXEMPLO SUL (CRM 111)", "MEDICO EXEMPLO SOL (CRM 222)")
  pular_sem_catalogo()
  amb <- carregar_scripts("src/03_gold", "01_construir_star_schema.R")
  g <- amb$construir_star_schema(s, sal_teste, catalogo_tuss22(), exibir_nome_profissional = TRUE)
  p <- g$tabelas$dim_profissional
  f <- g$tabelas$fato_agendamento
  expect_equal(g$controle$profissionais, 3L)
  expect_equal(g$controle$profissionais_grafias_unificadas, 1L)
  expect_equal(f$id_profissional[1], f$id_profissional[2])
  # M E S colide entre registros diferentes: recebe o registro
  expect_setequal(p$profissional, c("M F T", "M E S (CRM 111)", "M E S (CRM 222)", "Não informado"))
  expect_equal(g$controle$profissionais_nome_com_registro, 2L)
  # nome completo do Tasy nunca entra no modelo
  textos <- unlist(lapply(g$tabelas, function(t) unlist(t[vapply(t, is.character, TRUE)])))
  expect_false(any(grepl("Ficticio|FICTICIO|Exemplo|EXEMPLO|Teste|TESTE", textos)))
})

test_that("visao de gestao mantem os mesmos ids e pseudonimos da visao pseudonimizada", {
  g <- construir_gestao()
  m <- construir()
  expect_identical(g$tabelas$dim_profissional$pseudonimo, m$tabelas$dim_profissional$pseudonimo)
  expect_identical(g$tabelas$fato_agendamento$id_profissional, m$tabelas$fato_agendamento$id_profissional)
  expect_identical(m$tabelas$dim_profissional$profissional, m$tabelas$dim_profissional$pseudonimo)
  expect_identical(m$controle$visao, "PSEUDONIMIZADA")
})

test_that("visao de gestao grava em gold_gestao, separada da Gold", {
  testthat::skip_if_not_installed("arrow")
  g <- construir_gestao()
  amb <- carregar_scripts("src/03_gold", "01_construir_star_schema.R")
  tmp <- withr::local_tempdir()
  cam <- list(gold = file.path(tmp, "g"), gold_gestao = file.path(tmp, "gg"), gold_restrito = file.path(tmp, "r"))
  r <- amb$gravar_star_schema(g, cam)
  expect_true(startsWith(r$pasta_publica, cam$gold_gestao))
  expect_false(dir.exists(cam$gold))
})

test_that("periodo com dados vai do primeiro agendamento ao ultimo executado", {
  d <- construir()$tabelas$dim_data
  dentro <- d$data[d$periodo_com_dados]
  # silver_gold: agendamentos de 05/10 a 10/10; ultimo executado em 10/10; agendado em 07/10
  expect_equal(range(dentro), as.Date(c("2026-10-05", "2026-10-10")))
  expect_equal(nrow(d), 365L)
})

test_that("segredo curto e recusado", {
  expect_error(construir(sal = "curto"), "Segredo")
})

test_that("gravacao gera Parquet relegivel e manifesto", {
  testthat::skip_if_not_installed("arrow")
  m <- construir()
  amb <- carregar_scripts("src/03_gold", "01_construir_star_schema.R")
  tmp <- withr::local_tempdir()
  g <- amb$gravar_star_schema(m, list(gold = file.path(tmp, "g"), gold_restrito = file.path(tmp, "r")))
  expect_equal(nrow(g$manifesto), length(m$tabelas))
  expect_true(all(file.exists(file.path(g$pasta_publica, paste0(names(m$tabelas), ".parquet")))))
  expect_false(any(grepl("correspondencia", list.files(g$pasta_publica))))
})


# Cadeia 08-15 com extracao sintetica de 10 agendamentos:
# S01-S06 com codigo; S07 executado sem codigo com correcao;
# S08 executado sem codigo sem correcao; S09 bloqueio; S10 agendado sem codigo.

executar_cadeia <- function(expectativas = NULL) {
  pular_sem_catalogo()

  amb <- carregar_scripts("src/02_silver", c(
    "00_expectativas.R", "08_extrair_tuss_candidato.R", "09_classificar_status_tuss.R",
    "10_aplicar_ajustes_tuss.R", "11_enriquecer_descricao_tuss.R",
    "12_classificar_status_homologacao_tuss.R", "13_enriquecer_tuss_gerencial.R",
    "14_enriquecer_atendimento.R", "15_enriquecer_carater_tuss23.R"
  ))

  pasta <- withr::local_tempdir(.local_envir = parent.frame())
  ref <- referencias_controladas_sinteticas(pasta)

  r <- amb$extrair_tuss_candidato(silver_sintetica_06())
  r <- amb$classificar_status_tuss(r, expectativas)
  r <- amb$aplicar_ajustes_tuss(r, ref$ajustes, expectativas)
  r <- amb$enriquecer_descricao_tuss(r, catalogo_tuss22(), ref$excecao, expectativas)
  r <- amb$classificar_status_homologacao_tuss(r, expectativas)
  r <- amb$enriquecer_tuss_gerencial(r, expectativas)
  r <- amb$enriquecer_atendimento(r, ref$atendimento, expectativas)
  amb$enriquecer_carater_tuss23(
    r, arquivo_projeto("referencias_publicas", "tuss23_carater_ans_fhir_202309.csv"), expectativas
  )
}

test_that("estrutura final tem 111 colunas e preserva os registros", {
  r <- executar_cadeia()
  expect_equal(dim(r), c(10L, 111L))
  expect_identical(r[["Sequência interna"]], sprintf("S%02d", 1:10))
})

test_that("correcao reauditada preenche executado sem codigo", {
  r <- executar_cadeia()
  expect_identical(r$codigo_tuss_homologado[7], "30912105")
  expect_identical(r$status_homologacao_tuss[7], "CODIGO_TUSS22_ASSOCIADO")
})

test_that("executado e agendado sem codigo ficam pendentes, sem interromper", {
  r <- executar_cadeia()
  expect_identical(r$status_tuss[c(8, 10)], c("MARCADOR_0_SEM_CODIGO", "SEM_CODIGO_OUTRO_STATUS"))
  expect_identical(r$status_homologacao_tuss[c(8, 10)], rep("SEM_CODIGO_PENDENTE_REVISAO", 2))
  expect_identical(r$status_tuss_gerencial[c(8, 10)], rep("PENDENTE_REVISAO_TUSS", 2))
})

test_that("bloqueio permanece sem codigo, sem atendimento e sem carater", {
  r <- executar_cadeia()
  expect_identical(r$status_tuss_gerencial[9], "NAO_APLICAVEL_BLOQUEIO")
  expect_true(is.na(r$atendimento_homologado[9]))
  expect_true(is.na(r$codigo_tuss23_carater[9]))
})

test_that("descricao ausente somente quando nao ha codigo; excecao aplicada", {
  r <- executar_cadeia()
  expect_identical(is.na(r$descricao_tuss_ans_ref), is.na(r$codigo_tuss_homologado))
  expect_equal(sum(r$descricao_tuss_ans_ref == "Descricao historica", na.rm = TRUE), 2L)
})

test_that("carater mapeado para TUSS-23", {
  r <- executar_cadeia()
  expect_identical(r$codigo_tuss23_carater[1:4], c("1", "2", "1", "2"))
})

test_that("expectativas corretas passam e divergentes interrompem", {
  ok <- list("10_ajustes_tuss" = list(
    ajustes_aplicados = 1L, ajustes_fora_da_extracao = 4L,
    executadas_sem_codigo_pendentes = 1L, sem_codigo_final = 3L
  ))
  expect_no_error(executar_cadeia(ok))
  expect_error(
    executar_cadeia(list("10_ajustes_tuss" = list(ajustes_aplicados = 5L))),
    "ajustes_aplicados = 1 \\(esperado 5\\)"
  )
})

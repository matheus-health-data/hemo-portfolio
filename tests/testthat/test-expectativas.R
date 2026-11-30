
amb <- carregar_scripts("src/02_silver", "00_expectativas.R")

test_that("sem expectativas, nada e conferido", {
  expect_true(amb$conferir_expectativas("x", list(a = 1L), NULL))
  expect_true(amb$conferir_expectativas("x", list(a = 1L), list(outra = list(a = 9L))))
})

test_that("expectativa correta passa", {
  expect_true(amb$conferir_expectativas("x", list(a = 3L, b = 0L), list(x = list(a = 3L, b = 0L))))
})

test_that("expectativa divergente interrompe e informa o indicador", {
  expect_error(
    amb$conferir_expectativas("x", list(a = 1L), list(x = list(a = 5L))),
    "a = 1 \\(esperado 5\\)"
  )
})

test_that("indicador esperado e nao observado interrompe", {
  expect_error(
    amb$conferir_expectativas("x", list(a = 1L), list(x = list(b = 1L))),
    "sem indicador observado"
  )
})

test_that("expectativas de exemplo cobrem todas as etapas instrumentadas", {
  sys.source(arquivo_projeto("src/02_silver/expectativas/expectativas_exemplo.R"), envir = amb)
  e <- amb$expectativas_exemplo()
  expect_setequal(names(e), c(
    "07_pipeline", "09_status_tuss", "10_ajustes_tuss", "11_descricao_tuss",
    "12_status_homologacao_tuss", "13_tuss_gerencial", "14_atendimento", "15_carater_tuss23"
  ))
  # Toda etapa que declara registros declara o mesmo total
  r <- unlist(lapply(e, `[[`, "registros"))
  expect_length(unique(r), 1L)
})

test_that("hash aprovado vem do arquivo irmao; ausencia interrompe", {
  pasta <- withr::local_tempdir()
  f <- file.path(pasta, "ref.csv")
  writeLines("a,b", f)
  aprovar_referencia(f)
  expect_match(amb$sha_aprovado(f), "^[0-9a-f]{64}$")
  expect_error(amb$sha_aprovado(file.path(pasta, "sem_hash.csv")), "Hash aprovado ausente")
})

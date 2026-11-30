
amb <- carregar_scripts("src/02_silver", c("01_contrato_campos_tasy.R", "02_gerar_silver_tecnica.R"))

bronze_sintetica <- function(campos, pasta) {
  dados <- as.data.frame(
    setNames(replicate(length(campos), c("a", "b"), simplify = FALSE), campos),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  dados[["Sequência interna"]] <- c("1", "2")
  mapa <- data.frame(posicao = seq_along(campos), nome_original = campos, nome_tecnico = campos)
  banco <- file.path(pasta, "bronze.duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = banco)
  DBI::dbWriteTable(con, "bronze_hemodinamica", dados)
  DBI::dbWriteTable(con, "bronze_mapeamento_colunas", mapa)
  DBI::dbDisconnect(con, shutdown = TRUE)
  banco
}

nomes_esperados <- function() {
  x <- amb$campos_tasy_contrato()
  troca <- c(
    "Classificação da agenda" = "classificacao_agenda_codigo",
    "Nome usuário original" = "nome_usuario_original_pos24",
    "Nome usuário original__dup1" = "nome_usuario_original_pos58",
    "Classificação da agenda__dup1" = "classificacao_agenda_descricao"
  )
  x[x %in% names(troca)] <- troca[x[x %in% names(troca)]]
  x
}

test_that("contrato tem 94 campos unicos, com a chave", {
  x <- amb$campos_tasy_contrato()
  expect_length(x, 94L)
  expect_false(anyDuplicated(x) > 0)
  expect_true("Sequência interna" %in% x)
})

test_that("ordem diferente no export: Silver segue a ordem do contrato", {
  testthat::skip_if_not_installed("duckdb")
  set.seed(1)
  banco <- bronze_sintetica(sample(amb$campos_tasy_contrato()), withr::local_tempdir())
  s <- amb$gerar_silver_tecnica(banco)
  expect_identical(names(s), nomes_esperados())
})

test_that("Telefone e excluido da Silver", {
  testthat::skip_if_not_installed("duckdb")
  banco <- bronze_sintetica(append(amb$campos_tasy_contrato(), "Telefone", after = 23), withr::local_tempdir())
  s <- amb$gerar_silver_tecnica(banco)
  expect_false("Telefone" %in% names(s))
  expect_identical(names(s), nomes_esperados())
})

test_that("campo novo ou ausente fora do contrato interrompe", {
  testthat::skip_if_not_installed("duckdb")
  b1 <- bronze_sintetica(c(amb$campos_tasy_contrato(), "Email do paciente"), withr::local_tempdir())
  expect_error(amb$gerar_silver_tecnica(b1), "Novos: Email do paciente")
  b2 <- bronze_sintetica(setdiff(amb$campos_tasy_contrato(), "Sala"), withr::local_tempdir())
  expect_error(amb$gerar_silver_tecnica(b2), "Ausentes: Sala")
})

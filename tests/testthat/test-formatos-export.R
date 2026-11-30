
imp <- carregar_scripts("src/01_ingestao", "01_importar_tasy.R")
sil <- carregar_scripts("src/02_silver", c("01_contrato_campos_tasy.R", "02_gerar_silver_tecnica.R"))

# Mesmo conteudo sintetico gravado nos dois formatos de export do Tasy
gravar_export <- function(arquivo, sep, codificacao) {
  linhas <- c(
    paste("\"Status\"", "\"Data\"", "\"Sequência interna\"", "\"Procedimento\"", sep = sep),
    paste("\"\"", "\"05/10/2026\"", "\"900001\"", "\"Oclusão Percutânea\"", sep = sep),
    paste("\"Executada\"", "\"06/10/2026\"", "\"900002\"", "\"Cateterismo cardíaco\"", sep = sep)
  )
  con <- file(arquivo, open = "wb")
  writeBin(iconv(paste0(paste(linhas, collapse = "\r\n"), "\r\n"), "UTF-8", codificacao, toRaw = TRUE)[[1]], con)
  close(con)
  arquivo
}

test_that("formato TXT (UTF-8, tabulacao) e detectado", {
  f <- gravar_export(file.path(withr::local_tempdir(), "a.txt"), "\t", "UTF-8")
  expect_identical(imp$detectar_formato_tasy(f)$nome, "UTF8_TAB")
})

test_that("formato CSV (UTF-16LE, ponto e virgula) e detectado", {
  f <- gravar_export(file.path(withr::local_tempdir(), "a.csv"), ";", "UTF-16LE")
  expect_identical(imp$detectar_formato_tasy(f)$nome, "UTF16LE_PONTO_E_VIRGULA")
})

test_that("os dois formatos produzem exatamente os mesmos dados", {
  tmp <- withr::local_tempdir()
  a <- imp$importar_tasy(gravar_export(file.path(tmp, "a.txt"), "\t", "UTF-8"))
  b <- imp$importar_tasy(gravar_export(file.path(tmp, "b.csv"), ";", "UTF-16LE"))
  expect_identical(a$dados, b$dados)
  expect_identical(names(a$dados), c("Status", "Data", "Sequência interna", "Procedimento"))
  expect_identical(b$dados$Procedimento[2], "Cateterismo cardíaco")
  expect_identical(c(a$auditoria$formato, b$auditoria$formato), c("UTF8_TAB", "UTF16LE_PONTO_E_VIRGULA"))
})

test_that("datas sao padronizadas no formato historico", {
  x <- c("2026-10-05", "2026-10-05 08:30:15", "2026-10-05 08:30", "05/10/2026 08:30:59",
         "05/10/2026", "05/10/2026 08:30", "", NA, "texto 2026-10-05", "12345")
  esperado <- c("05/10/2026", "05/10/2026 08:30", "05/10/2026 08:30", "05/10/2026 08:30",
                "05/10/2026", "05/10/2026 08:30", "", NA, "texto 2026-10-05", "12345")
  expect_identical(sil$padronizar_datas_tasy(x), esperado)
})

test_that("de-para TUSS ignora aspas no nome do procedimento", {
  gold <- carregar_scripts("src/03_gold", "01_construir_star_schema.R")
  expect_identical(
    gold$normalizar_procedimento("Oclusao Percutanea de \"Shunts\" Intracardiacos"),
    gold$normalizar_procedimento("Oclusao Percutanea de Shunts Intracardiacos")
  )
})

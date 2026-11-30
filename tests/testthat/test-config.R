
amb <- carregar_scripts("src/00_ambiente", "config.R")

test_that("pasta segura dentro do OneDrive e recusada", {
  raiz <- withr::local_tempdir()
  onedrive <- file.path(raiz, "OneDrive")
  seguro <- file.path(onedrive, "dados_hemo")
  dir.create(seguro, recursive = TRUE)
  withr::local_envvar(HEMO_PASTA_SEGURA = seguro, OneDrive = onedrive,
                      OneDriveConsumer = "", OneDriveCommercial = "")
  expect_error(amb$caminhos_projeto(raiz_projeto()), "sincronizada")
})

test_that("pasta segura fora do OneDrive e aceita e os dados ficam nela", {
  raiz <- withr::local_tempdir()
  seguro <- file.path(raiz, "dados_hemo")
  dir.create(seguro, recursive = TRUE)
  withr::local_envvar(HEMO_PASTA_SEGURA = seguro, OneDrive = file.path(raiz, "OneDrive"),
                      OneDriveConsumer = "", OneDriveCommercial = "")
  c <- amb$caminhos_projeto(raiz_projeto())
  seguro <- normalizePath(seguro, winslash = "/")
  for (k in c("arquivo_export", "referencias_controladas", "gold", "gold_restrito", "sal_pseudonimo")) {
    expect_true(startsWith(c[[k]], seguro), info = k)
  }
  expect_length(c$extracoes_bronze, 0L)
})

test_that("pasta segura inexistente interrompe com orientacao", {
  withr::local_envvar(HEMO_PASTA_SEGURA = file.path(withr::local_tempdir(), "nao_existe"))
  expect_error(amb$caminhos_projeto(raiz_projeto()), "gerar_dados_exemplo")
})

test_that("caminho da Bronze exige MD5 valido", {
  expect_error(amb$caminho_bronze(list(seguro = "x"), "abc"), "Hash")
  expect_match(amb$caminho_bronze(list(seguro = "x"), strrep("a", 32)), "bronze_hemodinamica_a{32}\\.duckdb$")
})


amb <- carregar_scripts("src/02_silver", "20_consolidar_extracoes.R")

silver_mini <- function(chaves, idade = "50a", status = "Executada", trocar_homonimos = FALSE) {
  n <- length(chaves)
  s <- data.frame(
    "Sequência interna" = chaves,
    "Idade" = rep(idade, n),
    "Status da agenda" = rep(status, n),
    classificacao_agenda_codigo = rep("1", n),
    classificacao_agenda_descricao = rep("Habitual", n),
    nome_usuario_original_pos24 = rep("usuario_a", n),
    nome_usuario_original_pos58 = rep("usuario_b", n),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  if (trocar_homonimos) {
    s$classificacao_agenda_codigo <- "Habitual"
    s$classificacao_agenda_descricao <- "1"
  }
  s
}

test_that("primeira extracao prevalece; seguinte acrescenta so chaves novas", {
  c1 <- silver_mini(sprintf("K%02d", 1:20))
  c2 <- silver_mini(sprintf("K%02d", 11:30), idade = "51a")
  r <- amb$consolidar_extracoes(list(ext1 = c1, ext2 = c2))
  expect_equal(nrow(r$silver), 30L)
  expect_equal(r$relatorio$novos, c(20L, 10L))
  expect_equal(r$relatorio$ja_existentes, c(0L, 10L))
  expect_equal(r$relatorio$existentes_com_diferenca, c(0L, 10L))
  # versao original preservada nas chaves repetidas
  expect_true(all(r$silver$Idade[r$silver[["Sequência interna"]] %in% sprintf("K%02d", 11:20)] == "50a"))
  expect_identical(r$silver$id_extracao, c(rep("ext1", 20), rep("ext2", 10)))
  expect_identical(r$diferencas$campo, "Idade")
})

test_that("troca de campos homonimos interrompe", {
  c1 <- silver_mini(sprintf("K%02d", 1:20))
  c2 <- silver_mini(sprintf("K%02d", 1:20), trocar_homonimos = TRUE)
  expect_error(amb$consolidar_extracoes(list(ext1 = c1, ext2 = c2)), "troca de campos homonimos")
})

test_that("esquema diferente entre extracoes interrompe", {
  c1 <- silver_mini("K1")
  c2 <- silver_mini("K2"); c2$extra <- "x"
  expect_error(amb$consolidar_extracoes(list(ext1 = c1, ext2 = c2)), "esquema diferente")
})

test_that("status que avanca e atualizado; o resto do registro permanece original", {
  c1 <- silver_mini(sprintf("K%02d", 1:12))
  c1[["Status da agenda"]][3] <- "Agendado"
  c2 <- silver_mini(sprintf("K%02d", 1:12), idade = "51a")
  r <- amb$consolidar_extracoes(list(ext1 = c1, ext2 = c2))
  expect_identical(r$silver[["Status da agenda"]][3], "Executada")
  expect_identical(r$silver$Idade[3], "50a")
  expect_identical(r$silver$id_extracao[3], "ext1")
  expect_equal(r$relatorio$status_atualizados, c(0L, 1L))
  expect_identical(r$atualizacoes_status$transicao, "Agendado -> Executada")
})

test_that("retrocesso de status interrompe", {
  c1 <- silver_mini(sprintf("K%02d", 1:12))
  c2 <- silver_mini(sprintf("K%02d", 1:12))
  c2[["Status da agenda"]][5] <- "Agendado"
  expect_error(amb$consolidar_extracoes(list(ext1 = c1, ext2 = c2)), "Executada -> Agendado")
})

test_that("status que avanca com TUSS derivado divergente interrompe", {
  c1 <- silver_mini(sprintf("K%02d", 1:12)); c1$status_tuss <- "PREFIXO_EXTRAIDO_NAO_VALIDADO"
  c1[["Status da agenda"]][2] <- "Agendado"
  c2 <- silver_mini(sprintf("K%02d", 1:12)); c2$status_tuss <- "PREFIXO_EXTRAIDO_NAO_VALIDADO"
  c2$status_tuss[2] <- "MARCADOR_0_SEM_CODIGO"
  expect_error(amb$consolidar_extracoes(list(ext1 = c1, ext2 = c2)), "TUSS derivados divergentes")
})

test_that("lista sem nomes e recusada", {
  expect_error(amb$consolidar_extracoes(list(silver_mini("K1"))), "lista nomeada")
})


silver_auditoria <- function() {
  data.frame(
    "Data" = c("05/10/2026", "06/10/2026", "07/10/2026", "08/10/2026", "09/10/2026"),
    "Procedimento" = c("CATETERISMO CARDIACO E OU D COM CINEANGIOCORONARIOGRAFIA",
                       "CATETERISMO CARDIACO E OU D COM CINEANGIOCORONARIOGRAFIA",
                       "PROCEDIMENTO QUALQUER", "PROCEDIMENTO CORRIGIDO", ""),
    "Status da agenda" = c(rep("Executada", 4), "Bloqueada"),
    "codigo_tuss_candidato" = c("30911079", "30912105", "99999999", NA, NA),
    "codigo_tuss_homologado" = c("30911079", "30912105", "99999999", "50000802", NA),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

test_that("auditoria classifica origem, vigencia e concordancia", {
  pular_sem_catalogo()
  amb <- carregar_scripts("src/04_qualidade", "02_auditar_tuss.R")
  a <- amb$auditar_tuss(silver_auditoria(), catalogo_tuss22())

  expect_equal(a$resumo$registros, 5L)
  expect_equal(as.integer(a$resumo$origem[c("EXTRAIDO_DO_TASY", "CORRECAO_REAUDITADA", "SEM_CODIGO")]), c(3L, 1L, 1L))
  expect_equal(as.integer(a$resumo$vigencia["CODIGO_AUSENTE_NO_CATALOGO"]), 1L)
  expect_equal(a$resumo$procedimentos_com_varios_codigos, 1L)
  expect_equal(sum(a$pares$agendamentos), 5L)
})

test_that("codigo ausente no catalogo tem similaridade NA e e sinalizado", {
  pular_sem_catalogo()
  amb <- carregar_scripts("src/04_qualidade", "02_auditar_tuss.R")
  p <- amb$auditar_tuss(silver_auditoria(), catalogo_tuss22())$pares
  linha <- p[p$codigo_tuss == "99999999", ]
  expect_true(is.na(linha$similaridade))
  expect_true(linha$revisar)
})

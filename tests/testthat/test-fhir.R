
# Geracao FHIR a partir do modelo Gold sintetico.
# A validacao com o validator_cli.jar (Java) nao roda aqui por ser lenta;
# ver src/05_fhir/README.md.

gerar <- function() {
  pular_sem_catalogo()
  gold <- carregar_scripts("src/03_gold", "01_construir_star_schema.R")
  fhir <- carregar_scripts("src/05_fhir", "01_gerar_bundle_fhir.R")
  ambiente_teste <- new.env(parent = globalenv())
  ambiente_teste$test_that <- function(...) invisible(NULL)
  for (nome in c("raiz_projeto", "arquivo_projeto", "carregar_scripts", "catalogo_tuss22", "pular_sem_catalogo")) {
    ambiente_teste[[nome]] <- get(nome)
  }
  sys.source(arquivo_projeto("tests/testthat/test-star-schema.R"), envir = ambiente_teste)
  modelo <- gold$construir_star_schema(ambiente_teste$silver_gold(), strrep("a", 64), catalogo_tuss22())
  list(modelo = modelo, bundle = fhir$gerar_bundle_fhir(modelo, "VALIDACAO_SINTETICA"), fhir = fhir)
}

recursos <- function(b) lapply(b$entry, `[[`, "resource")
tipos <- function(b) vapply(recursos(b), `[[`, "", "resourceType")

test_that("finalidade diferente de validacao sintetica e recusada", {
  r <- gerar()
  expect_error(r$fhir$gerar_bundle_fhir(r$modelo, "USO_REAL"), "G0")
})

test_that("cada agendamento vira Appointment/Encounter ou Slot; Procedure so se executado", {
  r <- gerar()
  t <- table(tipos(r$bundle))
  f <- r$modelo$tabelas$fato_agendamento
  expect_equal(unname(t["Slot"]), sum(f$qtde_bloqueios))
  expect_equal(unname(t["Appointment"]), sum(f$qtde_executados + f$qtde_agendados))
  expect_equal(unname(t["Encounter"]), sum(f$qtde_executados + f$qtde_agendados))
  expect_equal(unname(t["Procedure"]), sum(f$qtde_executados))
  expect_equal(unname(t["Schedule"]), 1L)
})

test_that("todas as referencias internas resolvem para um fullUrl do bundle", {
  r <- gerar()
  urls <- vapply(r$bundle$entry, `[[`, "", "fullUrl")
  refs <- unlist(lapply(recursos(r$bundle), function(x) {
    v <- unlist(x); unname(v[grepl("reference$", names(v))])
  }))
  expect_true(length(refs) > 0)
  expect_true(all(refs %in% urls))
  expect_false(anyDuplicated(urls) > 0)
})

test_that("codigos usam os CodeSystems oficiais da ANS", {
  r <- gerar()
  s <- r$fhir$sistemas_fhir()
  proc <- Filter(function(x) x$resourceType == "Procedure", recursos(r$bundle))
  expect_true(all(vapply(proc, function(p) p$code$coding[[1]]$system, "") == s$cbhpm))
  enc <- Filter(function(x) x$resourceType == "Encounter" && !is.null(x$priority), recursos(r$bundle))
  expect_true(all(vapply(enc, function(p) p$priority$coding[[1]]$system, "") == s$tuss23))
})

test_that("Patient sem identificador, nome ou nascimento; profissional por pseudonimo", {
  r <- gerar()
  pac <- Filter(function(x) x$resourceType == "Patient", recursos(r$bundle))
  expect_true(all(vapply(pac, function(p) all(names(p) %in% c("resourceType", "text", "gender")), logical(1))))
  json <- jsonlite::toJSON(r$bundle, auto_unbox = TRUE)
  expect_false(grepl("FICTICIO", json))
  expect_false(grepl("900001", json))
  prat <- Filter(function(x) x$resourceType == "Practitioner", recursos(r$bundle))
  expect_true(all(grepl("^PROF-", vapply(prat, function(p) p$identifier[[1]]$value, ""))))
})

test_that("FHIR gerado da visao de gestao continua so com pseudonimo", {
  pular_sem_catalogo()
  gold <- carregar_scripts("src/03_gold", "01_construir_star_schema.R")
  fhir <- carregar_scripts("src/05_fhir", "01_gerar_bundle_fhir.R")
  ambiente_teste <- new.env(parent = globalenv())
  ambiente_teste$test_that <- function(...) invisible(NULL)
  for (nome in c("raiz_projeto", "arquivo_projeto", "carregar_scripts", "catalogo_tuss22", "pular_sem_catalogo")) {
    ambiente_teste[[nome]] <- get(nome)
  }
  sys.source(arquivo_projeto("tests/testthat/test-star-schema.R"), envir = ambiente_teste)
  g <- gold$construir_star_schema(ambiente_teste$silver_gold(), strrep("a", 64), catalogo_tuss22(),
                                  exibir_nome_profissional = TRUE)
  b <- fhir$gerar_bundle_fhir(g, "VALIDACAO_SINTETICA")
  expect_false(grepl("FICTICIO", jsonlite::toJSON(b, auto_unbox = TRUE)))
})

test_that("todo recurso tem narrativa XHTML", {
  r <- gerar()
  expect_true(all(vapply(recursos(r$bundle), function(x) grepl("^<div xmlns=", x$text$div), logical(1))))
})

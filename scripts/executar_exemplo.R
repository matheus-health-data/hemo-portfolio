
# EXECUCAO PONTA A PONTA COM DADOS SINTETICOS
#
# Bronze -> Silver (2 extracoes consolidadas) -> auditoria TUSS -> Gold
# (star schema em Parquet para o Power BI) -> Bundle HL7 FHIR R4.
#
# Pre-requisitos:
# - executar na raiz do projeto;
# - catalogo TUSS-22 em referencias_publicas/tuss-22.json (ver README);
# - dados gerados por scripts/gerar_dados_exemplo.R.
#
# Uso:
#   source("scripts/executar_exemplo.R"); resultado <- executar_exemplo()

executar_exemplo <- function(gravar = TRUE) {

  carregar <- function(...) {
    amb <- new.env(parent = globalenv())
    for (f in c(...)) sys.source(f, envir = amb, keep.source = FALSE)
    amb
  }

  cfg <- carregar("src/00_ambiente/config.R")
  caminhos <- cfg$caminhos_projeto()

  if (length(caminhos$extracoes_bronze) == 0L) {
    stop("Nenhuma extracao listada. Execute scripts/gerar_dados_exemplo.R.", call. = FALSE)
  }

  # 1. Bronze: uma por extracao, imutavel (nao sobrescreve)

  bronze <- carregar("src/01_ingestao/02_publicar_bronze.R")

  for (k in seq_along(caminhos$extracoes_bronze)) {
    id <- names(caminhos$extracoes_bronze)[k]
    if (!file.exists(cfg$caminho_bronze(caminhos, id))) {
      bronze$publicar_bronze(
        file.path(caminhos$seguro, "dados", "brutos", caminhos$extracoes_bronze[[k]]),
        simular = FALSE
      )
    }
  }

  # 2. Silver consolidada

  # A 1a extracao sintetica foi auditada: suas contagens sao conferidas
  # etapa a etapa (src/02_silver/expectativas/expectativas_exemplo.R).

  silver_env <- carregar(
    "src/02_silver/21_executar_silver_consolidada.R",
    "src/02_silver/expectativas/expectativas_exemplo.R"
  )
  expectativas <- stats::setNames(
    list(silver_env$expectativas_exemplo()),
    names(caminhos$extracoes_bronze)[1]
  )
  consolidacao <- silver_env$executar_silver_consolidada(caminhos, expectativas = expectativas)

  pipe <- carregar("src/02_silver/20_consolidar_extracoes.R")
  pipe$imprimir_consolidacao(consolidacao)

  silver <- consolidacao$silver

  # 3. Auditoria TUSS (somente agregados)

  qualidade <- carregar("src/04_qualidade/02_auditar_tuss.R")
  auditoria <- qualidade$auditar_tuss(silver, caminhos$catalogo_tuss22)
  qualidade$imprimir_auditoria_tuss(auditoria)

  # 4. Gold

  gold <- carregar("src/03_gold/01_construir_star_schema.R")
  sal <- readLines(caminhos$sal_pseudonimo, warn = FALSE)

  modelo <- gold$construir_star_schema(
    silver, sal, caminhos$catalogo_tuss22,
    arquivo_depara_tuss = caminhos$depara_tuss_revisao
  )
  rm(sal)

  gravacao <- NULL
  if (isTRUE(gravar) && requireNamespace("arrow", quietly = TRUE)) {
    gravacao <- gold$gravar_star_schema(modelo, caminhos)
  }
  gold$imprimir_star_schema(modelo, gravacao)

  # 5. FHIR (somente sintetico)

  fhir <- carregar("src/05_fhir/01_gerar_bundle_fhir.R")
  bundle <- fhir$gerar_bundle_fhir(modelo, finalidade = "VALIDACAO_SINTETICA")

  if (isTRUE(gravar)) {
    dir.create(caminhos$fhir, recursive = TRUE, showWarnings = FALSE)
    fhir$gravar_bundle_fhir(
      bundle,
      file.path(caminhos$fhir, paste0("bundle_sintetico_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".json"))
    )
  }

  cat("\nRECURSOS FHIR\n\n")
  print(fhir$resumir_bundle_fhir(bundle))

  invisible(list(
    consolidacao = consolidacao,
    auditoria = auditoria,
    modelo = modelo,
    gravacao = gravacao,
    bundle = bundle
  ))
}

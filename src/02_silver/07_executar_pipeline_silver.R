ler_hash_aprovado <- function(arquivo) {
  irmao <- paste0(arquivo, ".sha256")
  if (!file.exists(irmao)) stop("Hash aprovado do de-para ausente.", call. = FALSE)
  trimws(readLines(irmao, n = 1L, warn = FALSE))
}

executar_pipeline_silver <-
function(
    banco_bronze,
    arquivo_depara,
    pasta_projeto = getwd(),
    expectativas = NULL
) {

  # 1. Validar parametros

  stopifnot(
    is.character(banco_bronze),
    length(banco_bronze) == 1L,
    file.exists(banco_bronze),

    is.character(arquivo_depara),
    length(arquivo_depara) == 1L,
    file.exists(arquivo_depara),

    is.character(pasta_projeto),
    length(pasta_projeto) == 1L,

    is.null(expectativas) || is.list(expectativas),

    requireNamespace("digest", quietly = TRUE)
  )

  # 1A. Carregar configuracao central de caminhos

  script_config <- file.path(
    pasta_projeto,
    "src",
    "00_ambiente",
    "config.R"
  )

  stopifnot(file.exists(script_config))

  ambiente_config <- new.env(parent = baseenv())

  sys.source(
    script_config,
    envir = ambiente_config
  )

  caminhos <- ambiente_config$caminhos_projeto(pasta_projeto)

  # 2. Verificar integridade do de-para aprovado

  hash_aprovado <- ler_hash_aprovado(arquivo_depara)

  hash_atual <- digest::digest(
    arquivo_depara,
    algo = "sha256",
    file = TRUE
  )

  if (!identical(hash_atual, hash_aprovado)) {
    stop("CSV de convenios diferente da versao aprovada.")
  }

  # 3. Carregar o CSV de referencia

  mapa <- utils::read.csv2(
    arquivo_depara,
    fileEncoding = "UTF-8-BOM",
    colClasses = "character",
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  stopifnot(
    nrow(mapa) > 0L,
    identical(names(mapa), c("de", "para"))
  )

  # 4. Identificar scripts da Silver

  scripts <- file.path(
    pasta_projeto,
    "src",
    "02_silver",
    c(
      "00_expectativas.R",
      "01_contrato_campos_tasy.R",
      "02_gerar_silver_tecnica.R",
      "03_enriquecer_silver_base.R",
      "04_padronizar_lateralidade.R",
      "05_padronizar_carater.R",
      "06_padronizar_convenios.R",
      "08_extrair_tuss_candidato.R",
      "09_classificar_status_tuss.R",
      "10_aplicar_ajustes_tuss.R",
      "11_enriquecer_descricao_tuss.R",
      "12_classificar_status_homologacao_tuss.R",
      "13_enriquecer_tuss_gerencial.R",
      "14_enriquecer_atendimento.R",
      "15_enriquecer_carater_tuss23.R"
    )
  )

  stopifnot(all(file.exists(scripts)))

  # 5. Carregar funcoes em ambiente isolado

  ambiente <- new.env(parent = baseenv())

  for (script in scripts) {
    sys.source(
      script,
      envir = ambiente
    )
  }

  # 6. Gerar Silver tecnica

  tecnica <- ambiente$gerar_silver_tecnica(
    banco_bronze
  )

  stopifnot(
    is.data.frame(tecnica),
    ncol(tecnica) == 94L
  )

  # 7. Executar enriquecimento base

  resultado <- ambiente$enriquecer_silver_base(
    tecnica
  )

  # 8. Padronizar lateralidade

  resultado <- ambiente$padronizar_lateralidade(
    resultado
  )

  # 9. Padronizar carater operacional

  resultado <- ambiente$padronizar_carater(
    resultado
  )

  # 10. Padronizar convenios

  resultado <- ambiente$padronizar_convenios(
    resultado,
    mapa
  )

  # 10A. Extrair codigo TUSS candidato

  stopifnot(ncol(resultado) == 100L)

  antes_tuss <- resultado

  resultado <- ambiente$extrair_tuss_candidato(
    resultado
  )

  stopifnot(
    identical(
      resultado[names(antes_tuss)],
      antes_tuss
    )
  )


  # 10B. Classificar status TUSS

  stopifnot(ncol(resultado) == 101L)

  antes_status_tuss <- resultado

  resultado <- ambiente$classificar_status_tuss(
    resultado,
    expectativas = expectativas
  )

  stopifnot(
    identical(
      resultado[names(antes_status_tuss)],
      antes_status_tuss
    )
  )

  # 10C. Aplicar correcoes TUSS reauditadas

  stopifnot(ncol(resultado) == 102L)

  antes_ajustes_tuss <- resultado

  arquivo_ajustes_tuss <- caminhos$ajustes_tuss

  resultado <- ambiente$aplicar_ajustes_tuss(
    dados = resultado,
    arquivo_ajustes = arquivo_ajustes_tuss,
    expectativas = expectativas
  )

  stopifnot(
    nrow(resultado) == nrow(antes_ajustes_tuss),
    ncol(resultado) == 103L,
    identical(
      resultado[names(antes_ajustes_tuss)],
      antes_ajustes_tuss
    )
  )

  # 10D. Reconstruir descricoes TUSS

  stopifnot(ncol(resultado) == 103L)

  antes_descricao_tuss <- resultado

  arquivo_json_tuss <- caminhos$catalogo_tuss22

  arquivo_excecao_tuss <- caminhos$excecao_descricao_tuss

  resultado <- ambiente$enriquecer_descricao_tuss(
    dados = resultado,
    arquivo_json = arquivo_json_tuss,
    arquivo_excecao = arquivo_excecao_tuss,
    expectativas = expectativas
  )

  stopifnot(
    nrow(resultado) == nrow(antes_descricao_tuss),
    ncol(resultado) == 104L,
    identical(
      resultado[names(antes_descricao_tuss)],
      antes_descricao_tuss
    )
  )

  # 10E. Classificar status de homologacao TUSS

  stopifnot(ncol(resultado) == 104L)

  antes_status_homologacao_tuss <- resultado

  resultado <- ambiente$classificar_status_homologacao_tuss(
    dados = resultado,
    expectativas = expectativas
  )

  stopifnot(
    nrow(resultado) == nrow(antes_status_homologacao_tuss),
    ncol(resultado) == 105L,
    identical(
      names(resultado)[1:104],
      names(antes_status_homologacao_tuss)
    ),
    identical(
      tail(names(resultado), 1L),
      "status_homologacao_tuss"
    ),
    identical(
      resultado[names(antes_status_homologacao_tuss)],
      antes_status_homologacao_tuss
    )
  )

  # 10F. Enriquecer campos gerenciais TUSS

  stopifnot(ncol(resultado) == 105L)

  antes_tuss_gerencial <- resultado

  resultado <- ambiente$enriquecer_tuss_gerencial(
    dados = resultado,
    expectativas = expectativas
  )

  stopifnot(
    nrow(resultado) == nrow(antes_tuss_gerencial),
    ncol(resultado) == 107L,
    identical(
      names(resultado),
      c(
        names(antes_tuss_gerencial),
        "codigo_tuss_visualizacao",
        "status_tuss_gerencial"
      )
    ),
    identical(
      resultado[names(antes_tuss_gerencial)],
      antes_tuss_gerencial
    )
  )

  # 10G. Enriquecer atendimento homologado

  stopifnot(ncol(resultado) == 107L)

  antes_atendimento <- resultado

  arquivo_ajuste_atendimento <- caminhos$ajuste_atendimento

  resultado <- ambiente$enriquecer_atendimento(
    dados = resultado,
    arquivo_ajuste = arquivo_ajuste_atendimento,
    expectativas = expectativas
  )

  stopifnot(
    nrow(resultado) == nrow(antes_atendimento),
    ncol(resultado) == 108L,
    identical(
      names(resultado),
      c(names(antes_atendimento), "atendimento_homologado")
    ),
    identical(
      resultado[names(antes_atendimento)],
      antes_atendimento
    )
  )

  # 10H. Enriquecer carater TUSS-23

  stopifnot(ncol(resultado) == 108L)

  antes_tuss23 <- resultado

  arquivo_referencia_tuss23 <- caminhos$referencia_tuss23

  resultado <- ambiente$enriquecer_carater_tuss23(
    dados = resultado,
    arquivo_referencia = arquivo_referencia_tuss23,
    expectativas = expectativas
  )

  stopifnot(
    nrow(resultado) == nrow(antes_tuss23),
    ncol(resultado) == 111L,
    identical(
      names(resultado),
      c(
        names(antes_tuss23),
        "codigo_tuss23_carater",
        "descricao_tuss23_ref",
        "status_homologacao_carater"
      )
    ),
    identical(
      resultado[names(antes_tuss23)],
      antes_tuss23
    )
  )

  # 11. Validar estrutura

  stopifnot(
    nrow(resultado) == nrow(tecnica),
    ncol(resultado) == 111L
  )

  # 12. Validar identificadores

  chaves <- as.character(
    resultado[["Sequência interna"]]
  )

  stopifnot(
    !anyNA(chaves),
    all(nzchar(trimws(chaves))),
    anyDuplicated(chaves) == 0L
  )

  ambiente$conferir_expectativas(
    "07_pipeline",
    list(registros = nrow(resultado)),
    expectativas
  )

  # 13. Garantir preservacao dos campos originais

  stopifnot(
    identical(
      resultado[names(tecnica)],
      tecnica
    )
  )

  # 14. Retornar Silver enriquecida

  resultado
}

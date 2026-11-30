
# EXECUCAO DA SILVER CONSOLIDADA
#
# Para cada extracao em caminhos$extracoes_bronze (ordem de ingestao):
# 1. localiza a Bronze pelo id (MD5 do export); o .txt nao e necessario;
# 2. executa o pipeline Silver 07 com as expectativas da extracao,
#    quando existirem;
# 3. consolida sem sobrescrever (20_consolidar_extracoes.R).
#
# expectativas: lista nomeada por id_extracao (MD5), ex.:
#   list("<md5 da extracao>" = expectativas_exemplo())
#
# Somente memoria; nao grava arquivos.

executar_silver_consolidada <- function(
  caminhos,
  pasta_projeto = getwd(),
  expectativas = list()
) {

  extracoes <- caminhos$extracoes_bronze

  if (!is.character(extracoes) || length(extracoes) == 0L || is.null(names(extracoes))) {
    stop("Extracoes ausentes em caminhos$extracoes_bronze.", call. = FALSE)
  }

  cfg <- new.env(parent = baseenv())
  sys.source(file.path(pasta_projeto, "src", "00_ambiente", "config.R"), envir = cfg)

  pipe <- new.env(parent = globalenv())
  sys.source(file.path(pasta_projeto, "src", "02_silver", "07_executar_pipeline_silver.R"), envir = pipe)
  sys.source(file.path(pasta_projeto, "src", "02_silver", "20_consolidar_extracoes.R"), envir = pipe)

  ids <- names(extracoes)

  if (anyDuplicated(ids) != 0L) {
    stop("Mesma extracao listada mais de uma vez.", call. = FALSE)
  }

  silvers <- list()

  for (k in seq_along(ids)) {

    banco <- cfg$caminho_bronze(caminhos, ids[k])

    if (!file.exists(banco)) {
      stop(
        "Bronze nao publicada para ", extracoes[[k]],
        ". Execute publicar_bronze() antes.",
        call. = FALSE
      )
    }

    silvers[[ids[k]]] <- pipe$executar_pipeline_silver(
      banco_bronze = banco,
      arquivo_depara = caminhos$arquivo_depara_convenios,
      pasta_projeto = pasta_projeto,
      expectativas = expectativas[[ids[k]]]
    )
  }

  pipe$consolidar_extracoes(silvers)
}

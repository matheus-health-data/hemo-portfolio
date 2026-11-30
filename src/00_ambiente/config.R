
# CONFIGURACAO CENTRAL DE CAMINHOS
#
# Unico ponto de definicao dos locais usados pelo projeto.
#
# Pasta do projeto (versionada no Git):
# - codigo, documentacao, referencias publicas e referencias de exemplo.
#
# Pasta segura (dados), definida pela variavel de ambiente
# HEMO_PASTA_SEGURA. Sem a variavel, usa-se <projeto>/dados_exemplo,
# que recebe somente dados SINTETICOS (scripts/gerar_dados_exemplo.R).
#
# Em uso real, a pasta segura deve ficar fora do repositorio e fora de
# pastas sincronizadas em nuvem; a funcao interrompe se detectar OneDrive.
#
# Integridade: cada referencia controlada tem um arquivo irmao
# <arquivo>.sha256 com o hash aprovado (ver sha_aprovado() em
# src/02_silver/00_expectativas.R).
#
# RESTRICOES:
# - Nao cria pastas nem arquivos.
# - Nao le dados.

caminhos_projeto <- function(pasta_projeto = getwd()) {

  projeto <- normalizePath(
    pasta_projeto,
    winslash = "/",
    mustWork = TRUE
  )

  # 1. Localizar pasta segura

  seguro <- Sys.getenv("HEMO_PASTA_SEGURA", unset = "")

  if (!nzchar(seguro)) {
    seguro <- file.path(projeto, "dados_exemplo")
  }

  if (!dir.exists(seguro)) {
    stop(
      "Pasta segura nao encontrada. Defina HEMO_PASTA_SEGURA ",
      "ou gere os dados de exemplo (scripts/gerar_dados_exemplo.R).",
      call. = FALSE
    )
  }

  seguro <- normalizePath(
    seguro,
    winslash = "/",
    mustWork = TRUE
  )

  # 2. Impedir dados de saude em pasta sincronizada

  sincronizadas <- Sys.getenv(
    c("OneDrive", "OneDriveConsumer", "OneDriveCommercial"),
    unset = ""
  )

  sincronizadas <- unique(sincronizadas[nzchar(sincronizadas)])

  sincronizadas <- normalizePath(
    sincronizadas,
    winslash = "/",
    mustWork = FALSE
  )

  dentro_sincronizada <- vapply(
    sincronizadas,
    function(raiz) {
      startsWith(
        tolower(paste0(seguro, "/")),
        tolower(paste0(raiz, "/"))
      )
    },
    logical(1),
    USE.NAMES = FALSE
  )

  if (any(dentro_sincronizada)) {
    stop(
      "Pasta segura dentro de pasta sincronizada.",
      call. = FALSE
    )
  }

  # 3. Definir caminhos

  controladas <- file.path(seguro, "referencias_controladas")

  publicas <- file.path(projeto, "referencias_publicas")

  exemplo <- file.path(projeto, "referencias_exemplo")

  ferramentas <- file.path(seguro, "ferramentas")

  list(
    projeto = projeto,
    seguro = seguro,

    arquivo_export = file.path(
      seguro, "dados", "brutos", "export_agenda.txt"
    ),

    # Extracoes incorporadas, na ordem de ingestao (a primeira prevalece).
    # Nome = id da Bronze (MD5 do export); valor = arquivo de origem.
    # Lido de <pasta segura>/extracoes.csv (colunas id_extracao, arquivo),
    # gravado por scripts/gerar_dados_exemplo.R ou mantido manualmente.
    # Acrescentar novas extracoes SEMPRE ao final, apos publicar a Bronze.
    extracoes_bronze = ler_extracoes(seguro),

    # De-para de convenios aprovado pela gestao
    arquivo_depara_convenios = file.path(
      exemplo, "depara_convenios_exemplo.csv"
    ),

    referencias_controladas = controladas,

    ajustes_tuss = file.path(
      controladas, "ajustes_tuss.csv"
    ),

    excecao_descricao_tuss = file.path(
      controladas, "excecao_descricao_tuss.csv"
    ),

    ajuste_atendimento = file.path(
      controladas, "ajuste_atendimento.csv"
    ),

    referencias_publicas = publicas,

    # Catalogo TUSS-22 da ANS (publico, nao versionado; ver README)
    catalogo_tuss22 = file.path(
      publicas, "tuss-22.json"
    ),

    referencia_tuss23 = file.path(
      publicas, "tuss23_carater_ans_fhir_202309.csv"
    ),

    # Decisoes do faturamento (sem dados pessoais)
    depara_tuss_revisao = file.path(
      exemplo, "depara_tuss_exemplo.csv"
    ),

    java = Sys.getenv("HEMO_JAVA", unset = "java"),

    validador_fhir = file.path(
      ferramentas, "validator_cli.jar"
    ),

    # Guia FHIR da ANS (br.gov.ans.fhir#202309), copia local sem a
    # dependencia rnds#1.0.0 (inexistente nos registros publicos).
    # Ver src/05_fhir/README.md.
    pacote_fhir_ans = file.path(
      ferramentas, "fhir_pacotes", "br.gov.ans.fhir-202309-local", "package.tgz"
    ),

    # Gold para o Power BI (sem dados pessoais diretos)
    gold = file.path(seguro, "gold"),

    # Visao nominal opcional: igual a Gold, com nome abreviado do
    # profissional em dim_profissional (acesso restrito)
    gold_gestao = file.path(seguro, "gold_gestao"),

    # Correspondencias restritas (pseudonimo -> nome, id -> chave de origem)
    gold_restrito = file.path(seguro, "gold_restrito"),

    # Bundles FHIR (somente sinteticos ate a autorizacao institucional)
    fhir = file.path(seguro, "fhir"),

    # Segredo para pseudonimos estaveis (nunca versionar)
    sal_pseudonimo = file.path(seguro, "segredos", "sal_pseudonimo.txt")
  )
}

ler_extracoes <- function(seguro) {

  arquivo <- file.path(seguro, "extracoes.csv")

  if (!file.exists(arquivo)) {
    return(character())
  }

  e <- utils::read.csv(arquivo, colClasses = "character", stringsAsFactors = FALSE)

  if (!identical(names(e), c("id_extracao", "arquivo"))) {
    stop("extracoes.csv com estrutura inesperada.", call. = FALSE)
  }

  stats::setNames(e$arquivo, e$id_extracao)
}

# Banco Bronze identificado pelo MD5 da extracao

caminho_bronze <- function(caminhos, hash) {

  if (
    !is.character(hash) ||
    length(hash) != 1L ||
    !grepl("^[0-9a-f]{32}$", hash)
  ) {
    stop(
      "Hash da extracao invalido.",
      call. = FALSE
    )
  }

  file.path(
    caminhos$seguro,
    paste0("bronze_hemodinamica_", hash, ".duckdb")
  )
}

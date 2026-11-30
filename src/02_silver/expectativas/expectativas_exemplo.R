
# EXPECTATIVAS DA 1a EXTRACAO SINTETICA (scripts/gerar_dados_exemplo.R)
#
# Contagens auditadas por etapa. Em uso real, cada extracao homologada
# ganha o seu proprio arquivo (a "fotografia"), criado apos a auditoria,
# e qualquer divergencia interrompe o pipeline:
#
#   executar_pipeline_silver(..., expectativas = expectativas_exemplo())
#
# Uma extracao nova roda com expectativas = NULL ate ser auditada.

expectativas_exemplo <- function() {

  list(

    "07_pipeline" = list(
      registros = 306L
    ),

    "09_status_tuss" = list(
      prefixo_extraido = 287L,
      marcador_0_sem_codigo = 4L,
      marcador_hifen_sem_codigo = 15L,
      sem_codigo_outro_status = 0L
    ),

    "10_ajustes_tuss" = list(
      ajustes_aplicados = 4L,
      ajustes_fora_da_extracao = 0L,
      executadas_sem_codigo_pendentes = 0L,
      sem_codigo_final = 15L
    ),

    "11_descricao_tuss" = list(
      registros = 306L,
      com_candidato = 287L,
      corrigidos = 4L,
      sem_codigo = 15L,
      codigos_no_catalogo = 291L,
      linhas_excecao = 22L,
      descricoes_preenchidas = 291L
    ),

    "12_status_homologacao_tuss" = list(
      registros = 306L,
      codigo_associado = 291L,
      sem_codigo_bloqueio = 15L,
      sem_codigo_pendente = 0L
    ),

    "13_tuss_gerencial" = list(
      registros = 306L,
      codigo_associado = 291L,
      nao_aplicavel_bloqueio = 15L,
      pendente_revisao = 0L
    ),

    "14_atendimento" = list(
      registros = 306L,
      bloqueios = 15L,
      ajustes_aplicados = 1L,
      atendimentos_preenchidos = 291L
    ),

    "15_carater_tuss23" = list(
      registros = 306L,
      eletivo = 176L,
      urgencia = 77L,
      emergencia = 4L,
      carater_ausente = 49L,
      codigo_1 = 176L,
      codigo_2 = 81L,
      bloqueios = 15L
    )
  )
}

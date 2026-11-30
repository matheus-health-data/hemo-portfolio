
# CONTRATO DE CAMPOS DO EXPORT TASY (HEMODINAMICA)
#
# 94 campos tecnicos na ordem historica da Bronze original
# (primeira extracao publicada).
#
# A Silver seleciona estes campos pelo nome, nesta ordem, em qualquer
# extracao, mesmo que o Tasy altere a ordem das colunas do export.
#
# Campos excluidos: presentes em exports novos, nunca levados a Silver.
# Qualquer outro campo novo ou ausente interrompe o pipeline.

campos_tasy_contrato <- function() {
  c(
    "Status",
    "Data",
    "Início",
    "Duração",
    "Sala",
    "Paciente",
    "Procedimento",
    "Atendimento",
    "Cirurgia",
    "Prescrição",
    "Status da agenda",
    "Lado",
    "Cirurgião",
    "Anestesista",
    "Convênio",
    "Tipo de anestesia",
    "Classificação da agenda",
    "Motivos",
    "Idade",
    "Idade do paciente",
    "Sequência anterior",
    "Apresentação",
    "Caráter",
    "Nome usuário original",
    "Nome usuário atual",
    "Prontuário",
    "OPME",
    "Exige Sigilo",
    "Alergias",
    "CID",
    "Posição",
    "Tipo de classificação",
    "Protocolo de cancelamento",
    "Necessidades especiais",
    "Data de cancelamento",
    "Classificação da pessoa",
    "Usuário cancelamento",
    "Tempo do procedimento",
    "Tempo de higienização",
    "Justificativa de alteração",
    "Perfil do paciente",
    "Cobertura convênio",
    "Grupo OPME",
    "Permitir visita",
    "Motivo de encaixe da agenda",
    "Data aguardando atendimento",
    "Histórico nome",
    "Classificação do Procedimento",
    "Evento cirúrgico",
    "Sexo",
    "Autorização",
    "Especialidades do cirurgião",
    "Data de agendamento",
    "Data de confirmação",
    "Data prevista",
    "Diárias previstas",
    "Sequência interna",
    "Nome usuário original__dup1",
    "Usuário original",
    "Senha",
    "Marcado por",
    "Usuário da última alteração",
    "Observação",
    "Código de autorização",
    "Classificação da agenda__dup1",
    "Status do paciente",
    "Dias previstos de internação",
    "Setor / Unidade",
    "Porte",
    "Setor desejado",
    "Unidade desejada",
    "Dias previstos de internação/UTI",
    "Pacote",
    "Tipo de acomodação",
    "Regra de bloqueio",
    "Procedência",
    "Regra vigente",
    "Procedimento TUSS",
    "Corpo clínico",
    "Corpo assistencial",
    "Motivo fora prazo",
    "Equipamentos",
    "Paciente internado",
    "Históricos não lidos",
    "Data limite do convênio",
    "Data limite da agenda",
    "Justificativa fora de prazo",
    "Senha fila",
    "Data de bloqueio do faturamento",
    "Justificativa falta",
    "Tipo de guia",
    "Data de agendamento desejada",
    "Data de nascimento",
    "Código sistema externo"
  )
}

campos_tasy_excluidos <- function() {
  c(
    # Dado pessoal de contato; sem uso analitico (export de 2026-10-29)
    "Telefone"
  )
}

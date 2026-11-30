enriquecer_silver_base <-
function(dados) {

  stopifnot(
    is.data.frame(dados),
    all(c(
      "Sequência interna",
      "classificacao_agenda_descricao",
      "Atendimento"
    ) %in% names(dados)),
    !any(c(
      "classificacao_agenda_base",
      "atendimento_base"
    ) %in% names(dados))
  )

  # Validar identificadores

  chave <- as.character(
    dados[["Sequência interna"]]
  )

  stopifnot(
    !anyNA(chave),
    all(nzchar(trimws(chave))),
    anyDuplicated(chave) == 0L
  )

  # Preservar os campos originais

  resultado <- dados

  # Regra 1 - Classificacao da agenda

  resultado$classificacao_agenda_base <-
    as.character(
      dados$classificacao_agenda_descricao
    )

  # Normalizar ausentes somente na coluna derivada
  agenda_base <- resultado$classificacao_agenda_base
  agenda_base[!is.na(agenda_base) & trimws(agenda_base) == ""] <- NA_character_
  resultado$classificacao_agenda_base <- agenda_base

  # Regra 2 - Atendimento de origem
  # A correcao homologada sera aplicada separadamente

  resultado$atendimento_base <-
    as.character(
      dados$Atendimento
    )

  resultado
}

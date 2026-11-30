padronizar_lateralidade <-
function(dados) {

  stopifnot(
    is.data.frame(dados),
    "Lado" %in% names(dados),
    "Sequência interna" %in% names(dados),
    !"lado_padronizado" %in% names(dados)
  )

  resultado <- dados

  lado <- trimws(as.character(dados$Lado))

  lado[is.na(lado) | lado == ""] <- NA_character_

  # Categorias aceitas nesta versao
  categorias <- c(
    "Bilateral (ambos)",
    "Direito",
    "Esquerdo",
    "Não se aplica"
  )

  desconhecidos <- !is.na(lado) & !(lado %in% categorias)

  if (any(desconhecidos)) {
    stop(
      "Foram encontradas categorias de lateralidade ",
      "ainda nao mapeadas. Revisar antes de continuar."
    )
  }

  # Padronizacao identificada na auditoria de categorias
  lado[lado == "Bilateral (ambos)"] <- "Bilateral"

  resultado$lado_padronizado <- lado

  resultado
}

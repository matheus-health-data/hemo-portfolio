padronizar_carater <-
function(dados) {

  stopifnot(
    is.data.frame(dados),
    "Caráter" %in% names(dados),
    "Sequência interna" %in% names(dados),
    !"carater_operacional_padronizado" %in% names(dados)
  )

  resultado <- dados

  carater <- trimws(as.character(dados[["Caráter"]]))
  carater[is.na(carater) | carater == ""] <- NA_character_

  categorias <- c("Eletiva", "Urgência", "Emergência")

  if (any(!is.na(carater) & !(carater %in% categorias))) {
    stop("Categoria de caráter operacional não mapeada.")
  }

  carater[carater == "Eletiva"] <- "Eletivo"

  resultado$carater_operacional_padronizado <- carater

  resultado
}

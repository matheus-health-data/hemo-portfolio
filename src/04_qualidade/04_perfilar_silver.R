
# PERFIL DA SILVER PARA MODELAGEM DIMENSIONAL
#
# Mostra somente:
# - padroes mascarados de datas/horas/duracoes (digitos -> 9);
# - contagens de categorias nao identificaveis;
# - quantidade de valores distintos de campos de profissionais.
#
# NAO mostra nomes, prontuarios, atendimentos, datas de nascimento,
# observacoes ou qualquer valor individual identificavel.

perfilar_silver <- function(silver) {

  limpar <- function(x) {
    x <- trimws(as.character(x))
    x[is.na(x)] <- "<NA>"
    x[x == ""] <- "<VAZIO>"
    x
  }

  mascarar <- function(x) gsub("[0-9]", "9", limpar(x))

  temporais <- c(
    "Data", "Início", "Duração", "Data de agendamento",
    "Data de confirmação", "Data prevista", "Data de cancelamento",
    "Tempo do procedimento", "Tempo de higienização", "Idade"
  )

  categoricas <- c(
    "Status", "Status da agenda", "Sala", "Lado", "lado_padronizado",
    "carater_operacional_padronizado", "classificacao_agenda_base",
    "Tipo de anestesia", "convenio_nome_padronizado",
    "status_convenio_padronizado", "Especialidades do cirurgião",
    "Setor / Unidade", "Tipo de classificação", "Sexo",
    "status_homologacao_carater", "status_tuss_gerencial"
  )

  profissionais <- c("Cirurgião", "Anestesista")

  ausentes <- setdiff(c(temporais, categoricas, profissionais), names(silver))

  cat("\nPERFIL DA SILVER\n\n")
  cat("Registros:", nrow(silver), " Colunas:", ncol(silver), "\n")

  if (length(ausentes) > 0L) {
    cat("Campos nao encontrados:", paste(ausentes, collapse = " | "), "\n")
  }

  cat("\n== PADROES TEMPORAIS (mascarados)\n")
  for (campo in intersect(temporais, names(silver))) {
    cat("\n-", campo, "\n")
    print(sort(table(mascarar(silver[[campo]])), decreasing = TRUE))
  }

  cat("\n== CATEGORIAS\n")
  for (campo in intersect(categoricas, names(silver))) {
    cat("\n-", campo, "\n")
    print(sort(table(limpar(silver[[campo]])), decreasing = TRUE))
  }

  cat("\n== PROFISSIONAIS (somente quantidades)\n")
  for (campo in intersect(profissionais, names(silver))) {
    v <- limpar(silver[[campo]])
    cat(
      "-", campo, ": distintos =", length(unique(v[!v %in% c("<NA>", "<VAZIO>")])),
      " ausentes =", sum(v %in% c("<NA>", "<VAZIO>")),
      " com separador (,;/) =", sum(grepl("[,;/]", v)), "\n"
    )
  }

  invisible(NULL)
}

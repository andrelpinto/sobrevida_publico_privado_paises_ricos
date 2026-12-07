# =============================================================================
# Configuração comum do livro
# - caminhos dos dados
# - pacotes
# - paleta e funções auxiliares de formatação
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
  library(lubridate)
  library(survival)
  library(gt)
  library(gtsummary)
})

options(scipen = 999, dplyr.summarise.inform = FALSE)

# --- Caminhos ----------------------------------------------------------------
# Pasta "dados/" da raiz do projeto, com as subpastas:
#   brutos/seer, brutos/nordcan  -> tabelas internacionais baixadas
#   processados/                 -> dados_rhc_filtrado.xlsx, tabuas_mortalidade.xlsx
# Pode ser sobrescrita pela variável de ambiente SOBREVIDA_INPUT.
dir_input <- Sys.getenv("SOBREVIDA_INPUT", unset = "../dados")

# Pasta onde ficam os resultados pré-computados pelo R/00_preparar_dados.R
dir_dados <- "dados"
arq_resultados <- file.path(dir_dados, "resultados.rds")

# --- Constantes do estudo ----------------------------------------------------
ordem_cancer <- c("Mama", "Colo do útero", "Próstata", "Colorretal", "Pulmão")
ordem_grupo  <- c("Público", "Privado")

cores_grupo <- c("Público" = "#1564C4", "Privado" = "#439f0d")

ordem_paises <- c(
  "Brasil - Público", "Brasil - Privado", "EUA",
  "Dinamarca", "Finlândia", "Noruega", "Suécia", "Islândia"
)

cores_paises <- c(
  "Brasil - Público" = "#1564C4",
  "Brasil - Privado" = "#439f0d",
  "EUA"              = "#7a4e9c",
  "Dinamarca"        = "#9a9a9a",
  "Finlândia"        = "#b3b3b3",
  "Noruega"          = "#8a8a8a",
  "Suécia"           = "#a6a6a6",
  "Islândia"         = "#c4c4c4"
)

# --- Funções auxiliares ------------------------------------------------------

#' Formata proporção (0-1) como "xx,x%"
pct <- function(x, dig = 1) {
  paste0(formatC(100 * x, format = "f", digits = dig, decimal.mark = ","), "%")
}

#' Formata estimativa e IC 95% (escala 0-1) como "xx,x% (yy,y–zz,z)"
pct_ic <- function(est, lo, hi, dig = 1) {
  f <- function(v) formatC(100 * v, format = "f", digits = dig, decimal.mark = ",")
  paste0(f(est), "% (", f(lo), "–", f(hi), ")")
}

#' Formata inteiro com separador de milhar brasileiro
num <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")

#' Formata número decimal
dec <- function(x, dig = 1) formatC(x, format = "f", digits = dig, decimal.mark = ",")

#' Extrai uma linha de uma tabela de estimativas (colunas est, lo, hi)
#' e devolve o texto formatado "xx,x% (yy,y–zz,z)"
txt_ic <- function(tab, ...) {
  linha <- dplyr::filter(tab, ...)
  stopifnot(nrow(linha) == 1)
  pct_ic(linha$est, linha$lo, linha$hi)
}

#' Extrai apenas a estimativa pontual (0-1)
val <- function(tab, ..., col = "est") {
  linha <- dplyr::filter(tab, ...)
  stopifnot(nrow(linha) == 1)
  linha[[col]]
}

#' Converte rótulos de cut() ("[45,55)", "[0,45)", "[75,Inf)") em "45-54", "<45", "75+"
#' e devolve um fator ordenado pela idade inicial
rotulo_faixa <- function(x) {
  ini <- as.numeric(sub("^\\[(\\d+),.*", "\\1", x))
  fim <- sub("^\\[\\d+,(\\w+)\\)$", "\\1", x)
  rot <- case_when(
    ini == 0      ~ paste0("<", fim),
    fim == "Inf"  ~ paste0(ini, "+"),
    TRUE          ~ paste0(ini, "-", suppressWarnings(as.numeric(fim)) - 1)
  )
  niveis <- unique(rot[order(ini)])
  factor(rot, levels = niveis)
}

#' Tema ggplot padrão do relatório
tema_relatorio <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_blank(),
      strip.text         = element_text(face = "bold"),
      strip.background   = element_rect(fill = "grey95", colour = NA),
      legend.position    = "top",
      plot.title.position = "plot"
    )
}

#' Carrega os resultados pré-computados
carregar_resultados <- function() {
  if (!file.exists(arq_resultados)) {
    stop("Arquivo ", arq_resultados, " não encontrado. ",
         "Execute R/00_preparar_dados.R (o 'quarto render' faz isso automaticamente).")
  }
  readRDS(arq_resultados)
}

# Português nas tabelas do gtsummary
invisible(suppressMessages(gtsummary::theme_gtsummary_language(
  "pt", decimal.mark = ",", big.mark = "."
)))

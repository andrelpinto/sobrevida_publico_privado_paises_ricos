library(curl)
library(readxl)
library(dplyr)
library(purrr)
library(stringr)
library(readr)

options(scipen = 999)


url <- "https://ftp.ibge.gov.br/Tabuas_Completas_de_Mortalidade/Tabuas_Completas_de_Mortalidade_2020/xls/mulheres.xls"

curl::curl_download(url,
                    destfile = "dados/brutos/ibge/2020_mulheres.xls",
                    mode = "wb")

url <- "https://ftp.ibge.gov.br/Tabuas_Completas_de_Mortalidade/Tabuas_Completas_de_Mortalidade_2020/xls/homens.xls"

curl::curl_download(url,
                    destfile = "dados/brutos/ibge/2020_homens.xls",
                    mode = "wb")


url <- "https://ftp.ibge.gov.br/Tabuas_Completas_de_Mortalidade/Tabuas_Completas_de_Mortalidade_2019/xls/mulheres.xls"

curl::curl_download(url,
                    destfile = "dados/brutos/ibge/2019_mulheres.xls",
                    mode = "wb")

url <- "https://ftp.ibge.gov.br/Tabuas_Completas_de_Mortalidade/Tabuas_Completas_de_Mortalidade_2019/xls/homens.xls"

curl::curl_download(url,
                    destfile = "dados/brutos/ibge/2019_homens.xls",
                    mode = "wb")


url <- "https://ftp.ibge.gov.br/Tabuas_Completas_de_Mortalidade/Tabuas_Completas_de_Mortalidade_2018/xls/mulheres.xls"

curl::curl_download(url,
                    destfile = "dados/brutos/ibge/2018_mulheres.xls",
                    mode = "wb")

url <- "https://ftp.ibge.gov.br/Tabuas_Completas_de_Mortalidade/Tabuas_Completas_de_Mortalidade_2018/xls/homens.xls"

curl::curl_download(url,
                    destfile = "dados/brutos/ibge/2018_homens.xls",
                    mode = "wb")

url <- "https://ftp.ibge.gov.br/Tabuas_Completas_de_Mortalidade/Tabuas_Completas_de_Mortalidade_2017/xls/mulheres.xls"

curl::curl_download(url,
                    destfile = "dados/brutos/ibge/2017_mulheres.xls",
                    mode = "wb")

url <- "https://ftp.ibge.gov.br/Tabuas_Completas_de_Mortalidade/Tabuas_Completas_de_Mortalidade_2017/xls/homens.xls"

curl::curl_download(url,
                    destfile = "dados/brutos/ibge/2017_homens.xls",
                    mode = "wb")



# Pasta onde estão os arquivos
pasta <- "dados/brutos/ibge"

# Nomes simplificados das colunas
nomes <- c(
  "age",
  "qx",
  "Dx",
  "lx",
  "Lx",
  "Tx",
  "ex"
)


# Função para ler um arquivo
ler_tabua <- function(arquivo){

  # Extrai ano e sexo do nome do arquivo
  nome <- basename(arquivo)

  year <- str_extract(nome, "^\\d{4}") |> as.integer()

  sex <- case_when(
    str_detect(nome, "homens") ~ "male",
    str_detect(nome, "mulheres") ~ "female"
  )

  # Lê as duas partes da tabela
  parte1 <- read_excel(
    arquivo,
    range = "A7:G46",
    col_names = FALSE
  )

  parte1$...1 = as.character(parte1$...1)

  parte2 <- read_excel(
    arquivo,
    range = "A63:G103",
    col_names = FALSE
  )
parte2$...1 = as.character(parte2$...1)

  
  bind_rows(parte1, parte2) |>
    setNames(nomes) |>
    mutate(
      year = year,
      sex = sex
    ) |>
    mutate(
      age = as.integer(age),
      across(
        c(qx, Dx, lx, Lx, Tx, ex),
        ~parse_number(as.character(.),
                      locale = locale(decimal_mark = "."))
      )
    )
}

# Lista todos os arquivos
arquivos <- list.files(
  pasta,
  pattern = "\\.xls$",
  full.names = TRUE
)

# Lê todas as tábuas
tabuas_mortalidade <- map_dfr(arquivos, ler_tabua)

tabuas_mortalidade = tabuas_mortalidade |> 
  select(age, year, sex, Dx, qx, Lx, lx, Tx, ex) |>
  mutate(age = if_else(is.na(age), 80, age),
  qx = if_else(qx >= 1000, 999.99 ,qx),
  qx = qx/1000,
  mx = -log(1-qx)
  )

openxlsx::write.xlsx(
  tabuas_mortalidade,
  file = "dados/processados/tabuas_mortalidade.xlsx",
  overwrite = TRUE
)

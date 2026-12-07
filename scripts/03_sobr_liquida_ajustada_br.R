# Carregar pacotes
library(popEpi)   # survtab(), carrega o Epi (Lexis, cal.yr) automaticamente
library(lubridate)
library(tidyverse)
library(readxl)
library(gtsummary)
library(gt)
library(tibble)

options(scipen = 999)

## 1) Tábua de vida do IBGE -> tabela de risco populacional (pophaz) ---------
## Formato exigido pelo popEpi (mesmo do dataset de exemplo `popmort`):
## colunas sex, per (ano), age (idade), haz (taxa de risco anual)

pophaz <- read_xlsx("dados/processados/tabuas_mortalidade.xlsx") |>
  transmute(
    sex = sex,                       # >>> AJUSTAR: mesma codificação da coorte
    per = as.integer(year),
    age = as.integer(age),
    haz = Dx / Lx                      # taxa de mortalidade central (D(X,N)/L(X,N))
  )

## 2) Coorte oncológica --------------------------------------------------------
dados_surv <- read_excel('dados/processados/dados_rhc_filtrado.xlsx') |>
  select(
    DTDIAG,
    TOPOGRUP,
    SEXO,
    IDADE,
    ECGRUP,
    ULTINFO,
    DTULTINFO,
    DSCINST,
    CATEATEND
  ) |>
  mutate(cancer = case_when(
      TOPOGRUP == "C50" ~ "Mama",
      TOPOGRUP == "C53" ~ "Colo do útero",
      TOPOGRUP == "C61" ~ "Próstata",
      TOPOGRUP %in% c("C18", "C19", "C20") ~ "Colorretal",
      TOPOGRUP == "C34" ~ "Pulmão",
      TRUE ~ NA_character_), 

    # Reclassificação do evento sobrevida global
    status = case_when( #global
      ULTINFO %in% c(
        "1", # - VIVO, COM CÂNCER",
        "2" #- VIVO, SOE"
      ) ~ 0,

      ULTINFO %in% c(
        "3", #OBITO POR CANCER",
        "4" #OBITO POR OUTRAS CAUSAS, SOE"
      ) ~ 1,

      TRUE ~ NA_real_
    ),
    CATEATEND = case_when( 
      CATEATEND %in% c(1, 3) ~ 'Privado', 
      CATEATEND == 2 ~ 'Público',
      TRUE ~ NA_character_
    ),
      SEXO = case_when( 
      SEXO == 1 ~ 'male', 
      SEXO == 2 ~ 'female',
      TRUE ~ NA_character_
    ),
    # Tempo de sobrevida em meses
    tempo_sobrevida = as.numeric(ymd(DTULTINFO) - ymd(DTDIAG)) / 30.44,
    ECGRUP = factor(ECGRUP)
  ) |>
  filter(
    !is.na(status),
    !is.na(cancer),
    !is.na(tempo_sobrevida),
    tempo_sobrevida >= 0,
    #ECGRUP %in% c("0","I", "II", "III", 'IV')
    ECGRUP %in% c("I", "II", "III", 'IV'),
    IDADE >=15 & IDADE < 90,
    !(TOPOGRUP == "C61" & IDADE >= 80)
  )



coorte <- dados_surv |> 
  transmute(
    sex     = SEXO,                          # mesma codificação usada em pophaz$sex
    idade   = as.numeric(IDADE),
    dtdiag  = ymd(DTDIAG),
    dtfim   = ymd(DTULTINFO),
    status  = as.integer(status),           # 0 = censura, 1 = óbito
    grupo   = factor(CATEATEND, levels = c("Público", "Privado")),
    cancer   = factor(cancer)

  )


## 3) Objeto Lexis (Epi::Lexis) - marca entrada/saída em 2 escalas de tempo --
## `fot` (tempo de seguimento) é criado automaticamente pelo Lexis()
x <- Epi::Lexis(
  entry       = list(per = Epi::cal.yr(coorte$dtdiag), age = coorte$idade, fot = 0),
  exit        = list(per = Epi::cal.yr(coorte$dtfim)),
  exit.status = coorte$status,
  data        = coorte
)

## 4) Padronização por idade (ICSS) -------------------------------------------
## Os pesos ICSS só existem por faixas de 5 anos, então os cortes de idade
## (agegr.breaks) precisam ser múltiplos de 5 (exceto o último, Inf).
## >>> AJUSTAR o esquema (ICSS1/ICSS2/ICSS3) conforme o tipo tumoral -
## ICSS1: maioria dos cânceres epiteliais (risco cresce com a idade)
## ICSS2: incidência ~constante com a idade | ICSS3: predomínio em jovens
## (ver Corazziari et al., 2004, para a classificação por sítio tumoral)
data("ICSS", package = "popEpi")


# Cortes gerais
cortes_idade <- c(0, 45, 55, 65, 75, Inf)

# Cortes específicos para câncer de próstata
cortes_idade_C61 <- c(0, 55, 65, 75, 85, Inf)

# Grupos etários da próstata
#agegr_icss_C61 <- cut(
#  ICSS$age,
#  cortes_idade_C61,
#  right = FALSE
#)
#
## Agregação dos pesos ICSS
#pesos_icss_C61 <- aggregate(
#  ICSS1 ~ agegr_icss_C61,
#  data = ICSS,
#  FUN = sum
#)

agegr_icss   <- cut(ICSS$age, cortes_idade, right = FALSE)
pesos_icss1   <- aggregate(ICSS1 ~ agegr_icss, data = ICSS, FUN = sum)
pesos_icss2   <- aggregate(ICSS2 ~ agegr_icss, data = ICSS, FUN = sum)


pesos_icss_C61 <- data.frame(
  agegr_icss = c(
    "[0,55)",
    "[55,65)",
    "[65,75)",
    "[75,85)",
    "[85,Inf)"
  ),
  ICSS_C61 = c(
    19000,
    23000,
    29000,
    23478,
    5522
  )
)

pesos_icss_C61$agegr_icss = as.factor(pesos_icss_C61$agegr_icss)
pesos_icss_C61$ICSS_C61 = as.integer(pesos_icss_C61$ICSS_C61)


#x$agegr <- cut(x$idade, cortes_idade, right = FALSE)

x$agegr <- ifelse(
  x$cancer == "Próstata",
  as.character(cut(x$idade, cortes_idade_C61, right = FALSE)),
  as.character(cut(x$idade, cortes_idade, right = FALSE))
)

x$agegr <- factor(x$agegr)


x_C61 <- x |>
  filter(cancer == "Próstata") |>
  mutate(
    agegr = cut(
      idade,
      breaks = cortes_idade_C61,
      right = FALSE
    )
  )


x <- x |>
  filter(cancer != "Próstata") |>
  mutate(
    agegr = cut(
      idade,
      breaks = cortes_idade,
      right = FALSE
    )
  )

## 4) Sobrevida líquida - estimador Pohar-Perme, por grupo -------------------
#ICSS 1
st_icss1 <- popEpi::survtab(
  Surv(time = fot, event = lex.Xst) ~ grupo + cancer + adjust(agegr),
  data           = x,
  surv.type      = "surv.rel",
  relsurv.method = "pp",
  breaks         = list(fot = seq(0, 5, 1 / 12)),  # até 5 anos, passo mensal
  pophaz         = pophaz,
  weights        = pesos_icss1$ICSS1
)

st_icss1 <- as.data.frame(st_icss1) |> filter(cancer %in% c('Mama','Pulmão','Colorretal'))

tab_sobrevida_iccs1 <- st_icss1 |> filter(Tstop %in% c(5)) |> 
  select(grupo, cancer, r.pp.as, r.pp.as.lo, r.pp.as.hi)


# ICSS 2
st_icss2 <- popEpi::survtab(
  Surv(time = fot, event = lex.Xst) ~ grupo + cancer + adjust(agegr),
  data           = x,
  surv.type      = "surv.rel",
  relsurv.method = "pp",
  breaks         = list(fot = seq(0, 5, 1 / 12)),  # até 5 anos, passo mensal
  pophaz         = pophaz,
  weights        = pesos_icss2$ICSS2
)

st_icss2 <- as.data.frame(st_icss2) |> filter(cancer == 'Colo do útero')

tab_sobrevida_iccs2 <- st_icss2 |> filter(Tstop %in% c(5)) |>
  select(grupo, cancer, r.pp.as, r.pp.as.lo, r.pp.as.hi)


# ICSS C60
st_icss_c61 <- popEpi::survtab(
  Surv(time = fot, event = lex.Xst) ~ grupo + cancer + adjust(agegr),
  data           = x_C61,
  surv.type      = "surv.rel",
  relsurv.method = "pp",
  breaks         = list(fot = seq(0, 5, 1 / 12)),  # até 5 anos, passo mensal
  pophaz         = pophaz,
  weights        = pesos_icss_C61$ICSS_C61
)

st_icss_c61 <- as.data.frame(st_icss_c61) |> filter(cancer == 'Próstata')

tab_sobrevida_iccs_c61 <- st_icss_c61 |> filter(Tstop %in% c(5)) |>
  select(grupo, cancer, r.pp.as, r.pp.as.lo, r.pp.as.hi)


st_df = bind_rows(tab_sobrevida_iccs1,tab_sobrevida_iccs2,tab_sobrevida_iccs_c61)

openxlsx::write.xlsx(st_df,'dados/processados/sobrevida_liquida_brasil.xlsx')

st_icss = bind_rows(st_icss_c61,st_icss1,st_icss2)

openxlsx::write.xlsx(st_icss,'dados/processados/sobrevida_liquida_brasil_completa.xlsx')


## 5) Plotar tabela --------------------------
st_icss1 |> filter(Tstop %in% c(5)) |>
  select(grupo, cancer, r.pp.as, r.pp.as.lo, r.pp.as.hi) |> 
  mutate(
    r.pp.as = sprintf(
      "%.1f%% (%.1f-%.1f)",
      r.pp.as * 100,
      r.pp.as.lo * 100,
      r.pp.as.hi * 100
    )
  ) |> mutate(across(c(r.pp.as, r.pp.as.lo, r.pp.as.hi), ~ pmax(.x, 1))) |> 
  select(cancer, grupo, r.pp.as) |>
  pivot_wider(
    names_from = grupo,
    values_from = r.pp.as
  ) |>
  gt() |>
  cols_label(
    cancer = "Câncer",
    Público = "Público",
    Privado = "Privado"
  ) |>
  tab_header(
    title = "Sobrevida líquida em 5 anos por atendimento (IC 95%)"
  ) |>
  tab_options(
    table.font.size = px(12),
    heading.title.font.size = px(14),
    column_labels.font.weight = "bold"
  )



## 6) Sobrevida líquida - estimador Pohar-Perme, por grupo, estadio e sexo -------------------
# ICSS 1
st_icss1_sex <- popEpi::survtab(
  Surv(time = fot, event = lex.Xst) ~ grupo + cancer + sex + adjust(agegr),
  data           = x,
  surv.type      = "surv.rel",
  relsurv.method = "pp",
  breaks         = list(fot = seq(0, 5, 1 / 12)),  # até 5 anos, passo mensal
  pophaz         = pophaz,
  weights        = pesos_icss1$ICSS1
)

st_icss1_sex <- as.data.frame(st_icss1_sex) |> filter(cancer %in% c('Mama','Pulmão','Colorretal'))

tab_sobrevida_iccs1 <- st_icss1_sex |> filter(Tstop %in% c(5)) |> 
  select(grupo, cancer, sex, r.pp.as, r.pp.as.lo, r.pp.as.hi)


# ICSS 2
st_icss2_sex <- popEpi::survtab(
  Surv(time = fot, event = lex.Xst) ~ grupo + cancer + sex + adjust(agegr),
  data           = x,
  surv.type      = "surv.rel",
  relsurv.method = "pp",
  breaks         = list(fot = seq(0, 5, 1 / 12)),  # até 5 anos, passo mensal
  pophaz         = pophaz,
  weights        = pesos_icss2$ICSS2
)

st_icss2_sex <- as.data.frame(st_icss2_sex) |> filter(cancer == 'Colo do útero')

tab_sobrevida_iccs2 <- st_icss2_sex |> filter(Tstop %in% c(5)) |>
  select(grupo, cancer, sex, r.pp.as, r.pp.as.lo, r.pp.as.hi)


# ICSS C61
st_icss_c61_sex <- popEpi::survtab(
  Surv(time = fot, event = lex.Xst) ~ grupo + cancer + adjust(agegr),
  data           = x_C61,
  surv.type      = "surv.rel",
  relsurv.method = "pp",
  breaks         = list(fot = seq(0, 5, 1 / 12)),  # até 5 anos, passo mensal
  pophaz         = pophaz,
  weights        = pesos_icss_C61$ICSS_C61
)


st_icss_c61_sex <- as.data.frame(st_icss_c61_sex)

tab_sobrevida_iccs_c61_sex <- st_icss_c61_sex |> filter(Tstop %in% c(5)) |>
  select(grupo, cancer, r.pp.as, r.pp.as.lo, r.pp.as.hi)


st_df = bind_rows(tab_sobrevida_iccs1,tab_sobrevida_iccs2,tab_sobrevida_iccs_c61_sex)

st_df = st_df |> mutate(sex = if_else(cancer == 'Próstata', 'male',sex)) |> filter(r.pp.as < 1)


openxlsx::write.xlsx(st_df,'dados/processados/sobrevida_liquida_sexo_brasil.xlsx')

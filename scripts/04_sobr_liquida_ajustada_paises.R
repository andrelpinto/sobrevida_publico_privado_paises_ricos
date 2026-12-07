# Carregar pacotes
library(tidyverse)
library(readxl)
library(gtsummary)
library(gt)
options(scipen = 999)


# Brasil
BRA = read_xlsx('dados/processados/sobrevida_liquida_sexo_brasil.xlsx') |>
  select(
    pais = grupo,
    sex,
    cancer,
    survival = r.pp.as,
    lower = r.pp.as.lo,
    upper = r.pp.as.hi) |>
  mutate(
    pais =
      case_when(
    pais == 'Público' ~ "Brasil - Público",
    pais == 'Privado' ~ "Brasil - Privado"),
    survival = survival * 100,
    lower = lower * 100,
    upper = upper * 100)


# EUA
EUA_female <- read.csv('dados/brutos/seer/5years-survival-tables-female-(2016-2022)-SEER.csv',skip = 4, nrows = 5 ) |>
  select(
    cancer = `Cancer.Site`,
    survival = `X5.Year.Relative.Survival....`,
    lower = `Lower.95..C.I.`,
    upper = `Upper.95..C.I.`
  ) |>
  filter(
    cancer != "All Cancer Sites Combined",
    !is.na(survival)
  ) |>
  mutate(
    pais = "EUA",
    sex = "female"
  ) |>
  select(cancer, sex, pais, survival,lower,upper)


EUA_male <- read.csv('dados/brutos/seer/5years-survival-tables-male-(2016-2022)-SEER.csv',skip = 4, nrows = 5) |>
  select(
    cancer = `Cancer.Site`,
    survival = `X5.Year.Relative.Survival....`,
    lower = `Lower.95..C.I.`,
    upper = `Upper.95..C.I.`
  ) |>
  filter(
    cancer != "All Cancer Sites Combined",
    !is.na(survival)
  ) |>
  mutate(
    pais = "EUA",
    sex = "male"
  ) |>
  select(cancer, sex, pais, survival,lower,upper)

EUA = bind_rows(EUA_male,EUA_female)

# Países nórdicos - mulheres ---------------------------------------

NORD_female <- read_excel('dados/brutos/nordcan/NCdata-survival-tables-females-y(2015-2019).xlsx',sheet = '5-years') |>
  rename(cancer = Label) |>
  pivot_longer(
    cols = -cancer,
    names_to = "pais",
    values_to = "survival"
  ) |>
  mutate(sex = "female") |>
  extract(
    survival,
    into = c("survival", "lower", "upper"),
    regex = "([0-9.]+)\\[([0-9.]+)-([0-9.]+)\\]"
  ) %>%
  mutate(
    across(c(survival, lower, upper), as.numeric)
  )


# Países nórdicos - homens -----------------------------------------

NORD_male <- read_excel('dados/brutos/nordcan/NCdata-survival-tables-males-y(2015-2019).xlsx',sheet = '5-years') |>
  rename(cancer = Label) |>
  pivot_longer(
    cols = -cancer,
    names_to = "pais",
    values_to = "survival"
  ) |>
  mutate(sex = "male") |>
  extract(
    survival,
    into = c("survival", "lower", "upper"),
    regex = "([0-9.]+)\\[([0-9.]+)-([0-9.]+)\\]"
  ) %>%
  mutate(
    across(c(survival, lower, upper), as.numeric)
  )

NORD = bind_rows(NORD_male,NORD_female) |> filter(cancer %in% c("Lung","Colorectal","Prostate","Breast","Cervix uteri"))

# Juntar tudo -------------------------------------------------------
dados_comparacao <- bind_rows(
  BRA,
  NORD,
  EUA)


dados_comparacao <- dados_comparacao |>
  mutate(
    cancer = case_when(
      cancer %in% c("Colorretal", "Colorectal","Colon and Rectum (including Appendix)") ~ "Colorretal",
      cancer %in% c("Cervix uteri", "Cervix Uteri") ~ "Colo do útero",
      cancer %in% c("Breast") ~ "Mama",
      cancer %in% c("Lung","Lung and Bronchus") ~ "Pulmão",
      cancer %in% c("Prostate") ~ "Próstata",
      TRUE ~ cancer),
    pais = case_when(
    pais == 'Denmark' ~ "Dinamarca",
    pais == 'Finland' ~ "Finlândia",
    pais == 'Norway'  ~"Noruega",
    pais == 'Sweden'  ~"Suécia",
    pais == 'Iceland' ~ "Islândia",
    TRUE ~ pais),
    sex = if_else(sex == 'male','masculino','feminino')) |>
  filter(cancer %in% c("Colorretal","Colo do útero","Mama","Pulmão","Próstata"), pais != 'Faroe Islands', !(cancer == "Mama" & sex != 'feminino'))


dados_comparacao <- dados_comparacao |> 
  mutate(
    pais = factor(
      pais,
      levels = rev( c("Brasil - Público", "Brasil - Privado", "EUA", "Dinamarca", "Finlândia", "Noruega", "Suécia","Islândia") )
    ))

ggplot(
  dados_comparacao,
  aes(
    x = survival,
    y = pais,
    fill = pais
  )
) +
  geom_col(
    width = 0.65
  ) +
  geom_errorbar(
    aes(
      xmin = lower,
      xmax = upper
    ),
    width = 0.20,
    linewidth = 0.6
  ) +
  
  # 4 linhas = câncer | 2 colunas = sexo
  facet_grid(
    cancer ~ sex
  ) +
  
  geom_text(
    aes(
      label = round(survival, 1)
    ),
    hjust = 1.5,
    size = 3.5
  ) +
  
  labs(
    title = "Sobrevida líquida em 5 anos ajustada por idade",
    caption = "Fonte dos dados: FOSP (2015-2019), Nordcan 2.0 (2015-2019) e SEER (2016-2022)",
    x = "Sobrevida líquida (%)",
    y = NULL
  ) +
  
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20)
  ) +
  scale_fill_viridis_d(option = 'H',begin = 0.2,end = 0.8)+
  theme_bw(base_size = 13) +
  theme(
    legend.position = "none",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold"),
    strip.background = element_rect(
      fill = "grey95",
      color = NA
    )
  )

ggsave('output/figuras/sobrevida_paises.pdf',height = 15,width = 10)

ggsave('output/figuras/sobrevida_paises.jpeg',height = 15,width = 10)


##  plotar tabela Brasil --------------------------
tab_sobrevida_br_plot = BRA |>
  select(cancer, sex, pais, survival,lower,upper) |> 
  mutate(
    survival = sprintf(
      "%.1f%% (%.1f-%.1f)",
      survival,
      lower,
      upper
    )
  ) |> mutate(across(c(cancer, sex, pais, survival,lower,upper), ~ pmax(.x, 1))) |> 
  select(cancer, pais, sex, survival) |>
  pivot_wider(
    names_from = pais,
    values_from = survival
  )

tab_sobrevida_br_plot |> mutate(sex = if_else(sex == 'male','masculino','feminino')) |> 
  gt() |>
  cols_label(
    cancer = "Câncer",
    `Brasil - Público` = "Brasil - Público",
    `Brasil - Privado` = "Brasil - Privado",
    sex = 'Sexo'
  ) |>
  tab_header(
    title = "Sobrevida líquida em 5 anos por sexo (IC 95%)"
  ) |>
  tab_options(
    table.font.size = px(12),
    heading.title.font.size = px(14),
    column_labels.font.weight = "bold"
  )



# Brasil ------------------------------------------------------------

brasil_long <- tab_sobrevida_br_plot |>
  pivot_longer(
    cols = c(`Brasil - Público`, `Brasil - Privado`),
    names_to = "tipo",
    values_to = "survival"
  ) |>
  mutate(
    pais = tipo
  ) |>
  select(cancer, sex, pais, survival)

## 7) plotar tabela EUA --------------------------

EUA_female_long <- read.csv('dados/brutos/seer/5years-survival-tables-female-(2016-2022)-SEER.csv',skip = 4,nrows =5 ) |>
  select(
    cancer = `Cancer.Site`,
    survival = `X5.Year.Relative.Survival....`,
    lower = `Lower.95..C.I.`,
    upper = `Upper.95..C.I.`
  ) |>
  filter(
    cancer != "All Cancer Sites Combined",
    !is.na(survival)
  ) |>
  mutate(
    pais = "EUA",
    sex = "female",
    survival = sprintf(
      "%.1f%% [%.1f–%.1f]",
      survival, lower, upper
    )
  ) |>
  select(cancer, sex, pais, survival)


EUA_male_long <- read.csv('dados/brutos/seer/5years-survival-tables-male-(2016-2022)-SEER.csv',skip = 4,nrows =5 ) |>
  select(
    cancer = `Cancer.Site`,
    survival = `X5.Year.Relative.Survival....`,
    lower = `Lower.95..C.I.`,
    upper = `Upper.95..C.I.`
  ) |>
  filter(
    cancer != "All Cancer Sites Combined",
    !is.na(survival)
  ) |>
  mutate(
    pais = "EUA",
    sex = "male",
    survival = sprintf(
      "%.1f%% [%.1f–%.1f]",
      survival, lower, upper
    )
  ) |>
  select(cancer, sex, pais, survival)

# Países nórdicos - mulheres ---------------------------------------

fem_long <- read_excel('dados/brutos/nordcan/NCdata-survival-tables-females-y(2015-2019).xlsx',sheet = '5-years') |>
  rename(cancer = Label) |>
  pivot_longer(
    cols = -cancer,
    names_to = "pais",
    values_to = "survival"
  ) |>
  mutate(sex = "female")


# Países nórdicos - homens -----------------------------------------

male_long <- read_excel('dados/brutos/nordcan/NCdata-survival-tables-males-y(2015-2019).xlsx',sheet = '5-years') |>
  rename(cancer = Label) |>
  pivot_longer(
    cols = -cancer,
    names_to = "pais",
    values_to = "survival"
  ) |>
  mutate(sex = "male")


# Juntar tudo -------------------------------------------------------

dados_comparacao <- bind_rows(
  brasil_long,
  fem_long,
  male_long,
  EUA_male_long,
  EUA_female_long
)

dados_comparacao <- dados_comparacao |>
  mutate(
    cancer = case_when(
      cancer %in% c("Colorretal", "Colorectal","Colon and Rectum (including Appendix)") ~ "Colorretal",
      cancer %in% c("Cervix uteri", "Cervix Uteri") ~ "Colo do útero",
      cancer %in% c("Breast") ~ "Mama",
      cancer %in% c("Lung","Lung and Bronchus") ~ "Pulmão",
      cancer %in% c("Prostate") ~ "Próstata",
      TRUE ~ cancer
    ),
    sex = if_else(sex == 'male','masculino','feminino')
  ) |> filter(cancer %in% c("Colorretal","Colo do útero","Mama","Pulmão","Próstata"), pais != 'Faroe Islands', !(cancer == "Mama" & sex != 'feminino'))


dados_comparacao |> 
  pivot_wider(
    names_from = pais,
    values_from = survival
  ) |> 
  gt() |>
  sub_missing(
    missing_text = "-") |> 
  cols_label(
    cancer = "Câncer",
    sex = "Sexo",
    `Brasil - Público` = "Brasil - Público",
    `Brasil - Privado` = "Brasil - Privado",
    EUA = "EUA",
    Denmark = "Dinamarca",
    Finland = "Finlândia",
    Norway = "Noruega",
    Sweden = "Suécia",
    Iceland = "Islândia"
  ) |>
  tab_header(
    title = "Sobrevida líquida em 5 anos por sexo e país (IC 95%)",
    subtitle = 'Fonte dos dados: FOSP (2015-2019), Nordcan 2.0(2015-2019) e SEER(2016-2022)'
  ) |>
  tab_options(
    table.font.size = px(12),
    heading.title.font.size = px(14),
    column_labels.font.weight = "bold"
  )



#############################################################################

## 6) Curva de sobrevida líquida ----------------------------------------------
ggplot(st_df, aes(Tstop, r.pp.as, color = grupo)) +
  geom_step(linewidth = 1) +
  geom_ribbon(aes(ymin = r.pp.as.lo, ymax = r.pp.as.hi, fill = grupo),
              alpha = 0.15, color = NA) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(
    title = "Sobrevida líquida padronizada por idade (ICSS) - Público vs. Privado",
    x = "Anos desde o diagnóstico", y = "Sobrevida líquida", color = NULL, fill = NULL
  ) +
  theme_minimal(base_size = 13)

ggsave("output/figuras/curva_sobrevida_liquida.png", width = 8, height = 5, dpi = 300)


 
 
## 7) Comparação internacional -------------------------------------------------
## Sem microdados/tábuas de outros países, a comparação é feita com valores já
## publicados na literatura (CONCORD-3, SEER, EUROCARE) para o mesmo horizonte.
## >>> AJUSTAR os valores de referência
comparacao <- bind_rows(
  st_df |> filter(Tstop == 5) |>
    transmute(local = paste("Brasil -", grupo), surv_5a = r.pp),
  tibble::tibble(
    local   = c("EUA (SEER)", "Reino Unido (CONCORD-3)", "Alemanha (CONCORD-3)"),
    surv_5a = c(NA, NA, NA)   # preencher com valores da literatura
  )
)
 
ggplot(comparacao, aes(reorder(local, surv_5a), surv_5a, fill = local)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Sobrevida líquida em 5 anos - comparação internacional",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 13)
 
ggsave("output/figuras/comparacao_internacional.png", width = 8, height = 5, dpi = 300)
 
 
## NOTAS -----------------------------------------------------------------------
## - Confirme que `sex` está codificado igual em `pophaz` e em `coorte`.
## - Ajuste `breaks` (ex.: seq(0, 10, 1/12)) se quiser sobrevida em 10 anos.
## - Para comparar Público x Privado formalmente (razão de risco em excesso),
##   basta trocar `relsurv.method` continua "pp" e olhar se os IC (r.pp.lo/hi)
##   se sobrepõem nos tempos de interesse — ou ajustar por idade com
##   `adjust = ~idade` dentro de survtab(), sem precisar de outro pacote.


x |>
  as.data.frame() |>
  count(grupo, agegr) |>
  group_by(grupo) |>
  mutate(pct_coorte = n / sum(n)) |>
  left_join(
    pesos_icss |> rename(agegr = agegr_icss, pct_icss1 = ICSS1),
    by = "agegr"
  ) |>
  select(grupo, agegr, pct_coorte, pct_icss1)
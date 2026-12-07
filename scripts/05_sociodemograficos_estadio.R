options(scipen = 999)

# Pacotes --------------

library(tidyverse)
library(lubridate)
library(forestmodel)
library(survival)
library(survminer)
library(knitr)
library(kableExtra)
library(gtsummary)



# RHC ------------------
rhc = foreign::read.dbf("C:\\Users\\andre\\OneDrive - FUNDACAO PIO XII\\01_base_dados\\RHC_FOSP\\FOSP_dados_RHC_2026_04\\RHC_2000_2025_GERAL.DBF")

# Dados filtrado e decodificados -----------
dados <- rhc |> filter(ANODIAG >= 2015, ANODIAG <= 2019,IDADE >=15 & IDADE < 90) |>
  select(
    DTDIAG,
    Idade = IDADE,
    ESCOLARI,
    SEXO,
    FAIXAETAR,
    TOPOGRUP,
    ECGRUP,
    ULTINFO,
    DTULTINFO,
    DSCINST,
    CATEATEND,
    HABILITACAO = HABIT11
  ) |>
  mutate(
    DTULTINFO        = as.Date(DTULTINFO),

    # Reclassificação do evento sobrevida cancer-específico
    evento_SG = case_when( #global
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
    evento_SE = case_when( #cancer específica
      ULTINFO %in% c(
        "1", # - VIVO, COM CÂNCER",
        "2", # - VIVO, SOE"
        "4" # OBITO POR OUTRAS CAUSAS, SOE"
      ) ~ 0,

      ULTINFO %in% c(
        "3" #OBITO POR CANCER",
      ) ~ 1,
      TRUE ~ NA_real_
    ),
    CATEATEND = case_when( 
      CATEATEND %in% c(1, 3) ~ 'Privado', 
      CATEATEND == 2 ~ 'Público',
      TRUE ~ NA_character_
    ),
    # Tempo de sobrevida em meses
    tempo_sobrevida = as.numeric(
      DTULTINFO - DTDIAG
    ) / 30.44,
    ECGRUP = factor(ECGRUP)
  ) |>
  filter(
    !is.na(evento_SG),
    !is.na(evento_SE),
    !is.na(tempo_sobrevida),
    tempo_sobrevida > 0,
    ECGRUP %in% c("0","I", "II", "III", 'IV'),
    #ECGRUP %in% c("I", "II", "III", 'IV')
  ) |> filter(TOPOGRUP %in% c('C50','C53','C61','C18','C19','C20','C34'))



### Tabelas resumo

dados <- dados |>
  mutate(
    Cancer = case_when(
      TOPOGRUP == "C50" ~ "Mama",
      TOPOGRUP == "C53" ~ "Colo do útero",
      TOPOGRUP == "C61" ~ "Próstata",
      TOPOGRUP %in% c("C18", "C19", "C20") ~ "Colorretal",
      TOPOGRUP == "C34" ~ "Pulmão",
      TRUE ~ NA_character_
    ),Escolaridade = case_when(
                      ESCOLARI == 1 ~ "Analfabeto",
                      ESCOLARI == 2 ~ "Ensino Fundamental Incompleto",
                      ESCOLARI == 3 ~ "Ensino Fundamental Completo",
                      ESCOLARI == 4 ~ "Ensino Médio",
                      ESCOLARI == 5 ~ "Superior",
                      ESCOLARI == 9 ~ "Sem Informação",
                      TRUE ~ NA_character_
                    ), Sexo = case_when(
                      SEXO == 1 ~ "Masculino",
                      SEXO == 2 ~ "Feminino",
                      TRUE ~ NA_character_
                    ),
    Cancer = factor(
      Cancer,
      levels = c(
        "Mama",
        "Colo do útero",
        "Próstata",
        "Colorretal",
        "Pulmão"
      )
    )
  )

# sexo ----------------------
sexo = dados |> group_by(CATEATEND) |>
  count(Sexo) |>
  mutate (freq = round(n/sum(n)*100,1))

sexo <- sexo |> 
  mutate(
    # Público fica à esquerda, Privado à direita
    valor = if_else(CATEATEND == "Público", -freq, freq),
      CATEATEND = factor(
        CATEATEND,
        levels = rev(c(
          "Privado",
          "Público"
        )
       )
    ))

ggplot(
  sexo,
  aes(
    x = valor,
    y = Sexo,
    fill = CATEATEND
  )
) +
  geom_col(width = 0.7) +
  
  # Valores nas barras
  geom_text(
    aes(
      label = paste0(abs(freq), "%"),
      hjust = if_else(valor < 0, 1.1, -0.1)
    ),
    size = 3.5
  ) +
  
  # Linha central
  geom_vline(
    xintercept = 0,
    linewidth = 0.8
  ) +
  
  scale_x_continuous(
    labels = function(x) paste0(abs(x), "%"),
    expand = expansion(mult = c(0.12, 0.12))
  ) +
  
  scale_fill_manual(
    values = c(
      "Privado" = "#439f0d",
      "Público" = "#1564C4"
    )
  ) +
  
  labs(
    x = "Frequência relativa (%)",
    y = NULL,
    fill = "Atendimento"
  ) +
  
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 11)
  )

ggsave('output/figuras/sexo.jpeg',height = 3,width = 6)


# Escolaridade
escolaridade = dados |> group_by(CATEATEND) |>
  count(Escolaridade) |>
  mutate (freq = round(n/sum(n)*100,1))


escolaridade <- escolaridade |> 
  mutate(
    # Público fica à esquerda, Privado à direita
    valor = if_else(CATEATEND == "Público", -freq, freq),
    
    # Ordem das categorias de escolaridade
    Escolaridade = factor(
      Escolaridade,
      levels = c(
        "Sem Informação",
        "Superior",
        "Ensino Médio",
        "Ensino Fundamental Completo",
        "Ensino Fundamental Incompleto",
        "Analfabeto"
      )
    ),
    
    # Ordem do atendimento
    CATEATEND = factor(
      CATEATEND,
      levels = c("Público", "Privado")
    )
  )


ggplot(
  escolaridade,
  aes(
    x = valor,
    y = Escolaridade,
    fill = CATEATEND
  )
) +
  geom_col(width = 0.7) +
  
  # Valores nas barras
  geom_text(
    aes(
      label = paste0(abs(freq), "%"),
      hjust = if_else(valor < 0, 1.1, -0.1)
    ),
    size = 3.5
  ) +
  
  # Linha central
  geom_vline(
    xintercept = 0,
    linewidth = 0.8
  ) +
  
  scale_x_continuous(
    labels = function(x) paste0(abs(x), "%"),
    expand = expansion(mult = c(0.12, 0.12))
  ) +
  
  scale_fill_manual(
    values = c(
      "Privado" = "#439f0d",
      "Público" = "#1564C4"
    )
  ) +
  
  labs(
    x = "Frequência relativa (%)",
    y = NULL,
    fill = "Atendimento"
  ) +
  
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 11)
  )

ggsave('output/figuras/escolaridade.jpeg',height = 6,width = 10)


# faixa etária

faixa_etaria = dados |> group_by(CATEATEND) |>
  count(FAIXAETAR) |>
  mutate (freq = round(n/sum(n)*100,1))


faixa_etaria <- faixa_etaria |> 
  mutate(
    # Público fica à esquerda, Privado à direita
    valor = if_else(CATEATEND == "Público", -freq, freq),
    # Mantém a ordem desejada
    FAIXAETAR = factor(
      FAIXAETAR,
      levels = c( "00-09",
                  "10-19",
                  "20-29",
                  "30-39",
                  "40-49",
                  "50-59",
                  "60-69",
                  "70+"
    )
   )
  )

ggplot(
  faixa_etaria,
  aes(
    x = valor,
    y = FAIXAETAR,
    fill = CATEATEND
  )
) +
  geom_col(width = 0.7) +
  
  # Valores nas barras
  geom_text(
    aes(
      label = paste0(abs(freq), "%"),
      hjust = if_else(valor < 0, 1.1, -0.1)
    ),
    size = 3.5
  ) +
  
  # Linha central
  geom_vline(
    xintercept = 0,
    linewidth = 0.8
  ) +
  
  scale_x_continuous(
    labels = function(x) paste0(abs(x), "%"),
    expand = expansion(mult = c(0.12, 0.12))
  ) +
  scale_y_discrete(limits = rev)+
  scale_fill_manual(
    values = c(
      "Privado" = "#439f0d",
      "Público" = "#1564C4"
    )
  ) +
  
  labs(
    x = "Frequência relativa (%)",
    y = NULL,
    fill = "Atendimento"
  ) +
  
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 11)
  )+ guides(fill = guide_legend(reverse = TRUE))

ggsave('output/figuras/faixa_etaria.jpeg',height = 6,width = 10)



# Estadio

Estadio = dados |> group_by(Cancer,CATEATEND) |>
  count(ECGRUP) |>
  mutate (freq = round(n/sum(n)*100,1))

# Ordem dos estádios
Estadio <- Estadio |> 
  mutate(
    ECGRUP = factor(
      ECGRUP,
      levels = rev(c("0", "I", "II", "III", "IV"))
    ),
    Cancer = factor(
      Cancer,
      levels = rev( c("Mama",
                      "Colo do útero",
                      "Próstata",
                      "Colorretal",
                      "Pulmão"))
    ),
    CATEATEND = factor(
      CATEATEND,
      levels = c("Público", "Privado")
    )
  )

ggplot(
  Estadio,
  aes(
    x = freq,
    y = Cancer,
    fill = ECGRUP
  )
) +
  geom_col(width = 0.7) +
  
  geom_text(
    aes(
      label = paste0(freq)
    ),
    position = position_stack(vjust = 0.5),
    size = 3
  ) +
  
  facet_wrap(~ CATEATEND) +
  
  scale_fill_viridis_d(end = 0.9,begin = 0.2
  ) +
  
  scale_x_continuous(
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  labs(
    x = "Distribuição dos casos (%)",
    y = NULL,
    title = "Distribuição do estádio clínico por câncer e categoria de atendimento"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold"),
    legend.position = "top"
  )+ guides(fill = guide_legend(reverse = TRUE))

ggsave('output/figuras/estadio.jpeg',height = 6,width = 12)


# sobrevida

modelo = survfit(Surv(time = tempo_sobrevida, event = evento_SG) ~ CATEATEND + Cancer,
                        data = dados)

s <- summary(modelo, times = 60)

sobrevida_5anos <- data.frame(
  estrata = s$strata,
  surv = s$surv,
  lower = s$lower,
  upper = s$upper
) |>
  tidyr::extract(
    estrata,
    into = c("Atendimento", "Cancer"),
    regex = "CATEATEND=(.*), Cancer=(.*)"
  ) |> mutate(Cancer = trimws(Cancer))



sobrevida_5anos <- sobrevida_5anos %>%
  mutate(
    Cancer = factor(
      Cancer,
      levels = rev(c(
        "Mama",
        "Colo do útero",
        "Próstata",
        "Colorretal",
        "Pulmão"
      ))
    ),
    Atendimento = factor(
      Atendimento,
      levels = c("Público", "Privado")
    )
  )

# Gráfico

ggplot(
  sobrevida_5anos,
  aes(
    x = surv,
    y = Cancer,
    fill = Atendimento
  )
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.65
  ) +
  
  geom_errorbar(
    aes(
      xmin = lower,
      xmax = upper
    ),
    position = position_dodge(width = 0.75),
    width = 0.20,
    linewidth = 0.6
  ) +
  
  geom_text(
    aes(
      label = scales::percent(surv, accuracy = 0.1),
      x = upper + 0.015
    ),
    position = position_dodge(width = 0.75),
    hjust = 0,
    size = 3.5
  ) +
  
  scale_x_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1),
    expand = expansion(mult = c(0, 0.08))
  ) +
  
  scale_fill_manual(
    values = c(
      "Privado" = "#439f0d",
      "Público" = "#1564C4"
    )
  ) +
  
  labs(
    title = "Sobrevida global bruta em 5 anos por tipo de câncer e categoria de atendimento  (IC 95%)",
    subtitle = 'todos estadios',
    x = "Sobrevida global bruta",
    y = NULL,
    fill = "Atendimento"
  ) +
  
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

ggsave('output/figuras/sobrevida.jpeg',height = 8,width = 12)






# sobrevida

modelo = survfit(Surv(time = tempo_sobrevida, event = evento_SE) ~ CATEATEND + Cancer,
                        data = dados)

s <- summary(modelo, times = 60)

sobrevida_5anos <- data.frame(
  estrata = s$strata,
  surv = s$surv,
  lower = s$lower,
  upper = s$upper
) |>
  tidyr::extract(
    estrata,
    into = c("Atendimento", "Cancer"),
    regex = "CATEATEND=(.*), Cancer=(.*)"
  ) |> mutate(Cancer = trimws(Cancer))



sobrevida_5anos <- sobrevida_5anos %>%
  mutate(
    Cancer = factor(
      Cancer,
      levels = rev(c(
        "Mama",
        "Colo do útero",
        "Próstata",
        "Colorretal",
        "Pulmão"
      ))
    ),
    Atendimento = factor(
      Atendimento,
      levels = c("Público", "Privado")
    )
  )

# Gráfico

ggplot(
  sobrevida_5anos,
  aes(
    x = surv,
    y = Cancer,
    fill = Atendimento
  )
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.65
  ) +
  
  geom_errorbar(
    aes(
      xmin = lower,
      xmax = upper
    ),
    position = position_dodge(width = 0.75),
    width = 0.20,
    linewidth = 0.6
  ) +
  
  geom_text(
    aes(
      label = scales::percent(surv, accuracy = 0.1),
      x = upper + 0.015
    ),
    position = position_dodge(width = 0.75),
    hjust = 0,
    size = 3.5
  ) +
  
  scale_x_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1),
    expand = expansion(mult = c(0, 0.08))
  ) +
  
  scale_fill_manual(
    values = c(
      "Privado" = "#439f0d",
      "Público" = "#1564C4"
    )
  ) +
  
  labs(
    title = "Sobrevida câncer específica em 5 anos por tipo de câncer e categoria de atendimento (IC 95%)",
    subtitle = 'todos estadios',
    x = "Probabilidade de sobrevida",
    y = NULL,
    fill = "Atendimento"
  ) +
  
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

ggsave('output/figuras/sobrevida_SE.jpeg',height = 8,width = 12)

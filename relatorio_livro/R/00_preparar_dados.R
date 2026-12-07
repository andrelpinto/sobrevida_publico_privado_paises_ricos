# =============================================================================
# 00_preparar_dados.R
#
# Prepara todos os resultados usados no livro e salva em dados/resultados.rds.
# Reproduz a lógica dos scripts do projeto:
#   - scripts/01_filtrar_rhc.R            (extração do RHC/FOSP)
#   - scripts/02_tabua_mortalidade.R      (tábuas do IBGE)
#   - scripts/03_sobr_liquida_ajustada_br.R
#   - scripts/04_sobr_liquida_ajustada_paises.R
#   - scripts/05_sociodemograficos_estadio.R
#   - scripts/relatorio_SG.qmd / relatorio_SE.qmd
#
# É executado automaticamente pelo `quarto render` (pre-render). Só recalcula
# se algum arquivo de entrada (ou este script) for mais novo que o .rds.
# Para forçar o recálculo: apague dados/resultados.rds.
# =============================================================================

source("R/config.R")
suppressPackageStartupMessages(library(popEpi))

arq <- list(
  rhc      = file.path(dir_input, "processados", "dados_rhc_filtrado.xlsx"),
  tabuas   = file.path(dir_input, "processados", "tabuas_mortalidade.xlsx"),
  seer_f   = file.path(dir_input, "brutos", "seer", "5years-survival-tables-female-(2016-2022)-SEER.csv"),
  seer_m   = file.path(dir_input, "brutos", "seer", "5years-survival-tables-male-(2016-2022)-SEER.csv"),
  nord_f   = file.path(dir_input, "brutos", "nordcan", "NCdata-survival-tables-females-y(2015-2019).xlsx"),
  nord_m   = file.path(dir_input, "brutos", "nordcan", "NCdata-survival-tables-males-y(2015-2019).xlsx")
)

faltando <- names(arq)[!file.exists(unlist(arq))]
if (length(faltando) > 0) {
  stop("Arquivos de entrada não encontrados em '", dir_input, "': ",
       paste(faltando, collapse = ", "),
       "\nDefina a variável de ambiente SOBREVIDA_INPUT com o caminho correto.")
}

# --- Precisa recalcular? -----------------------------------------------------
if (file.exists(arq_resultados)) {
  t_saida   <- file.mtime(arq_resultados)
  t_entrada <- max(file.mtime(c(unlist(arq), "R/00_preparar_dados.R", "R/config.R")))
  if (t_saida > t_entrada) {
    message("resultados.rds está atualizado - nada a fazer.")
    quit(save = "no", status = 0)
  }
}

dir.create(dir_dados, showWarnings = FALSE)
message("Preparando resultados...")

# =============================================================================
# 1. Tábuas de mortalidade (IBGE) -> pophaz
# =============================================================================
tabuas <- read_excel(arq$tabuas)

pophaz <- tabuas |>
  transmute(
    sex = sex,
    per = as.integer(year),
    age = as.integer(age),
    haz = Dx / Lx            # taxa central de mortalidade m(x) = D(x)/L(x)
  )

# =============================================================================
# 2. Coorte RHC/FOSP
# =============================================================================
rhc <- read_excel(arq$rhc) |>
  mutate(
    DTDIAG    = as.Date(DTDIAG),
    DTULTINFO = as.Date(DTULTINFO),
    ECGRUP    = as.character(ECGRUP),
    ULTINFO   = as.character(ULTINFO)
  )

base <- rhc |>
  mutate(
    cancer = case_when(
      TOPOGRUP == "C50" ~ "Mama",
      TOPOGRUP == "C53" ~ "Colo do útero",
      TOPOGRUP == "C61" ~ "Próstata",
      TOPOGRUP %in% c("C18", "C19", "C20") ~ "Colorretal",
      TOPOGRUP == "C34" ~ "Pulmão"
    ),
    cancer = factor(cancer, levels = ordem_cancer),
    grupo = case_when(
      CATEATEND %in% c(1, 3) ~ "Privado",
      CATEATEND == 2         ~ "Público"
    ),
    grupo = factor(grupo, levels = ordem_grupo),
    sexo = case_when(SEXO == 1 ~ "Masculino", SEXO == 2 ~ "Feminino"),
    sex  = case_when(SEXO == 1 ~ "male",      SEXO == 2 ~ "female"),
    escolaridade = case_when(
      ESCOLARI == 1 ~ "Analfabeto",
      ESCOLARI == 2 ~ "Fundamental incompleto",
      ESCOLARI == 3 ~ "Fundamental completo",
      ESCOLARI == 4 ~ "Ensino médio",
      ESCOLARI == 5 ~ "Superior",
      TRUE          ~ "Sem informação"
    ),
    escolaridade = factor(escolaridade, levels = c(
      "Analfabeto", "Fundamental incompleto", "Fundamental completo",
      "Ensino médio", "Superior", "Sem informação"
    )),
    idade = as.numeric(IDADE),
    faixa_etaria = cut(
      idade,
      breaks = c(15, 30, 40, 50, 60, 70, 80, 90),
      labels = c("15-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80-89"),
      right = FALSE
    ),
    estadio = ECGRUP,
    # Sobrevida global: óbito por qualquer causa
    evento_SG = case_when(ULTINFO %in% c("1", "2") ~ 0,
                          ULTINFO %in% c("3", "4") ~ 1),
    # Sobrevida câncer-específica: óbito por câncer
    evento_SE = case_when(ULTINFO %in% c("1", "2", "4") ~ 0,
                          ULTINFO == "3"               ~ 1),
    tempo_meses = as.numeric(DTULTINFO - DTDIAG) / 30.44,
    ano_diag    = year(DTDIAG)
  )

# --- Fluxo de seleção --------------------------------------------------------
passo <- function(d, rotulo) tibble(etapa = rotulo, n = nrow(d))

f0 <- base
f1 <- f0 |> filter(!is.na(grupo))
f2 <- f1 |> filter(idade >= 15, idade < 90)
f3 <- f2 |> filter(estadio %in% c("0", "I", "II", "III", "IV"))
f4 <- f3 |> filter(!is.na(evento_SG), !is.na(tempo_meses), tempo_meses > 0)
coorte_desc <- f4                                   # descritiva e Kaplan-Meier
f5 <- f4 |> filter(estadio != "0")
f6 <- f5 |> filter(!(cancer == "Próstata" & idade >= 80))
coorte_ns_base <- f6                                # sobrevida líquida

fluxo <- bind_rows(
  passo(f0, "Casos extraídos do RHC/FOSP (2015-2019; mama, colo do útero, próstata, colorretal e pulmão)"),
  passo(f1, "Com categoria de atendimento informada"),
  passo(f2, "Idade entre 15 e 89 anos"),
  passo(f3, "Estádio clínico definido (0, I, II, III ou IV)"),
  passo(f4, "Situação vital e tempo de seguimento válidos (coorte descritiva)"),
  passo(f5, "Excluído estádio 0 (in situ)"),
  passo(f6, "Excluída próstata com 80 anos ou mais (coorte da sobrevida líquida)")
) |>
  mutate(excluidos = lag(n) - n)

ultinfo_dist <- base |>
  count(ULTINFO) |>
  mutate(p = n / sum(n))

estadio_bruto <- f2 |>
  mutate(estadio_cat = case_when(
    estadio %in% c("0", "I", "II", "III", "IV") ~ estadio,
    estadio == "X" ~ "X (não avaliado)",
    estadio == "Y" ~ "Y (não se aplica)",
    TRUE ~ "Sem informação"
  )) |>
  count(cancer, grupo, estadio_cat) |>
  group_by(cancer, grupo) |>
  mutate(p = n / sum(n)) |>
  ungroup()

# =============================================================================
# 3. Descritivos
# =============================================================================
desc <- coorte_desc |>
  select(grupo, cancer, sexo, idade, faixa_etaria, escolaridade, estadio, ano_diag, sex,
         tempo_meses, evento_SG, evento_SE)

# =============================================================================
# 4. Kaplan-Meier: sobrevida global (SG) e câncer-específica (SE) em 5 anos
# =============================================================================
km_5anos <- function(dados, evento, por) {
  f <- as.formula(paste0("Surv(tempo_meses, ", evento, ") ~ ", paste(por, collapse = " + ")))
  fit <- survfit(f, data = dados)
  s <- summary(fit, times = 60, extend = TRUE)
  estratos <- as.character(s$strata)
  out <- tibble(estrato = estratos, surv = s$surv, lower = s$lower, upper = s$upper,
                n_risco = s$n.risk)
  # separa "a=x, b=y"
  partes <- str_split(out$estrato, ", ")
  for (i in seq_along(por)) {
    out[[por[i]]] <- trimws(map_chr(partes, ~ sub("^[^=]+=", "", .x[i])))
  }
  out |> select(-estrato)
}

km_tab <- bind_rows(
  km_5anos(coorte_desc, "evento_SG", c("grupo", "cancer")) |>
    mutate(desfecho = "Global", estadios = "0-IV"),
  km_5anos(coorte_desc |> filter(estadio != "0"), "evento_SG", c("grupo", "cancer")) |>
    mutate(desfecho = "Global", estadios = "I-IV"),
  km_5anos(coorte_desc, "evento_SE", c("grupo", "cancer")) |>
    mutate(desfecho = "Câncer-específica", estadios = "0-IV"),
  km_5anos(coorte_desc |> filter(estadio != "0"), "evento_SE", c("grupo", "cancer")) |>
    mutate(desfecho = "Câncer-específica", estadios = "I-IV")
)

km_estadio <- bind_rows(
  km_5anos(coorte_desc, "evento_SG", c("grupo", "cancer", "estadio")) |>
    mutate(desfecho = "Global"),
  km_5anos(coorte_desc, "evento_SE", c("grupo", "cancer", "estadio")) |>
    mutate(desfecho = "Câncer-específica")
)

# Curvas completas (para o anexo): por câncer e por conjunto de estádios
# (0-IV, I-IV e cada estádio isoladamente)
conj_estadios <- list(
  "0-IV" = c("0", "I", "II", "III", "IV"),
  "I-IV" = c("I", "II", "III", "IV"),
  "0" = "0", "I" = "I", "II" = "II", "III" = "III", "IV" = "IV"
)

km_curvas <- map_dfr(c("evento_SG", "evento_SE"), function(ev) {
  map_dfr(ordem_cancer, function(cc) {
    imap_dfr(conj_estadios, function(est, nome) {
      d <- coorte_desc |> filter(cancer == cc, estadio %in% est)
      if (nrow(d) == 0) return(NULL)
      f <- as.formula(paste0("Surv(tempo_meses, ", ev, ") ~ grupo"))
      fit <- survfit(f, data = d)
      n_grupos <- n_distinct(d$grupo)
      p <- NA_real_
      if (n_grupos > 1) {
        lr <- survdiff(f, data = d)
        p  <- 1 - pchisq(lr$chisq, df = length(lr$n) - 1)
      }
      grp <- if (is.null(fit$strata)) rep(unique(d$grupo), length(fit$time)) else
        rep(trimws(sub("grupo=", "", names(fit$strata))), fit$strata)
      tibble(
        tempo = fit$time, surv = fit$surv, lower = fit$lower, upper = fit$upper,
        n_risco = fit$n.risk,
        grupo = grp,
        cancer = cc,
        estadios = nome,
        desfecho = if_else(ev == "evento_SG", "Global", "Câncer-específica"),
        p_logrank = p
      )
    })
  })
})

# =============================================================================
# 5. Completude do seguimento
# =============================================================================
seguimento <- coorte_ns_base |>
  mutate(
    perdido_5a = evento_SG == 0 & tempo_meses < 60,
    fim_pot = pmin(as.numeric(as.Date("2025-12-31") - DTDIAG) / 30.44, 1e9)
  ) |>
  group_by(grupo, cancer) |>
  summarise(
    n = n(),
    obitos = sum(evento_SG),
    obitos_5a = sum(evento_SG == 1 & tempo_meses <= 60),
    censurados_antes_5a = sum(perdido_5a),
    p_censurados_antes_5a = mean(perdido_5a),
    mediana_seg_vivos = median(tempo_meses[evento_SG == 0]),
    .groups = "drop"
  )

# Mediana de seguimento pelo Kaplan-Meier reverso
seg_reverso <- map_dfr(ordem_grupo, function(g) {
  d <- coorte_ns_base |> filter(grupo == g)
  fit <- survfit(Surv(tempo_meses, 1 - evento_SG) ~ 1, data = d)
  tibble(grupo = g, mediana_seg = unname(summary(fit)$table["median"]))
})

# =============================================================================
# 6. Sobrevida líquida - Pohar-Perme padronizada por idade (ICSS)
# =============================================================================
coorte <- coorte_ns_base |>
  transmute(
    sex, idade,
    dtdiag = DTDIAG, dtfim = DTULTINFO,
    status = as.integer(evento_SG),
    grupo, cancer = droplevels(cancer), estadio
  )

x_all <- Epi::Lexis(
  entry       = list(per = Epi::cal.yr(coorte$dtdiag), age = coorte$idade, fot = 0),
  exit        = list(per = Epi::cal.yr(coorte$dtfim)),
  exit.status = coorte$status,
  data        = coorte
)

data("ICSS", package = "popEpi")
cortes_idade     <- c(0, 45, 55, 65, 75, Inf)
cortes_idade_C61 <- c(0, 55, 65, 75, 85, Inf)

agegr_icss  <- cut(ICSS$age, cortes_idade, right = FALSE)
pesos_icss1 <- aggregate(ICSS1 ~ agegr_icss, data = ICSS, FUN = sum)
pesos_icss2 <- aggregate(ICSS2 ~ agegr_icss, data = ICSS, FUN = sum)
pesos_icss_C61 <- c(19000, 23000, 29000, 23478, 5522)

pesos_tab <- bind_rows(
  tibble(esquema = "ICSS 1 (mama, colorretal, pulmão)",
         faixa = as.character(pesos_icss1$agegr_icss), peso = pesos_icss1$ICSS1),
  tibble(esquema = "ICSS 2 (colo do útero)",
         faixa = as.character(pesos_icss2$agegr_icss), peso = pesos_icss2$ICSS2),
  tibble(esquema = "Próstata (adaptado)",
         faixa = c("[0,55)", "[55,65)", "[65,75)", "[75,85)", "[85,Inf)"),
         peso = pesos_icss_C61)
) |>
  group_by(esquema) |>
  mutate(p = peso / sum(peso)) |>
  ungroup()

x_C61 <- x_all |>
  filter(cancer == "Próstata") |>
  mutate(agegr = cut(idade, breaks = cortes_idade_C61, right = FALSE))

x <- x_all |>
  filter(cancer != "Próstata") |>
  mutate(agegr = cut(idade, breaks = cortes_idade, right = FALSE))

rodar_pp <- function(formula, dados, pesos, ph = pophaz) {
  st <- popEpi::survtab(
    formula,
    data           = dados,
    surv.type      = "surv.rel",
    relsurv.method = "pp",
    breaks         = list(fot = seq(0, 5, 1 / 12)),
    pophaz         = ph,
    weights        = pesos
  )
  as_tibble(as.data.frame(st))
}

# Tábua estendida explicitamente (sensibilidade): 2015-2016 recebem as taxas
# de 2017 e 2021-2026 recebem as taxas de 2020.
pophaz_ext <- bind_rows(
  pophaz,
  map_dfr(2015:2016, ~ pophaz |> filter(per == min(pophaz$per)) |> mutate(per = .x)),
  map_dfr((max(pophaz$per) + 1):2026, ~ pophaz |> filter(per == max(pophaz$per)) |> mutate(per = .x))
)

f_geral <- Surv(time = fot, event = lex.Xst) ~ grupo + cancer + adjust(agegr)
f_sexo  <- Surv(time = fot, event = lex.Xst) ~ grupo + cancer + sex + adjust(agegr)

message("  Pohar-Perme geral...")
ns_curvas <- bind_rows(
  rodar_pp(f_geral, x, pesos_icss1$ICSS1) |>
    filter(cancer %in% c("Mama", "Pulmão", "Colorretal")),
  rodar_pp(f_geral, x, pesos_icss2$ICSS2) |>
    filter(cancer == "Colo do útero"),
  rodar_pp(f_geral, x_C61, pesos_icss_C61) |>
    filter(cancer == "Próstata")
) |>
  mutate(cancer = factor(as.character(cancer), levels = ordem_cancer),
         grupo = factor(as.character(grupo), levels = ordem_grupo))

ns_5anos <- ns_curvas |>
  filter(abs(Tstop - 5) < 1e-8) |>
  select(grupo, cancer, est = r.pp.as, lo = r.pp.as.lo, hi = r.pp.as.hi)

ns_1ano <- ns_curvas |>
  filter(abs(Tstop - 1) < 1e-8) |>
  select(grupo, cancer, est = r.pp.as, lo = r.pp.as.lo, hi = r.pp.as.hi)

message("  Pohar-Perme com tábua estendida (sensibilidade)...")
ns_sens_tabua <- bind_rows(
  rodar_pp(f_geral, x, pesos_icss1$ICSS1, pophaz_ext) |>
    filter(cancer %in% c("Mama", "Pulmão", "Colorretal")),
  rodar_pp(f_geral, x, pesos_icss2$ICSS2, pophaz_ext) |>
    filter(cancer == "Colo do útero"),
  rodar_pp(f_geral, x_C61, pesos_icss_C61, pophaz_ext) |>
    filter(cancer == "Próstata")
) |>
  filter(abs(Tstop - 5) < 1e-8) |>
  transmute(grupo = as.character(grupo), cancer = as.character(cancer),
            est_ext = r.pp.as, lo_ext = r.pp.as.lo, hi_ext = r.pp.as.hi)

message("  Pohar-Perme por sexo...")
ns_sexo <- bind_rows(
  rodar_pp(f_sexo, x, pesos_icss1$ICSS1) |>
    filter(cancer %in% c("Mama", "Pulmão", "Colorretal")),
  rodar_pp(f_sexo, x, pesos_icss2$ICSS2) |>
    filter(cancer == "Colo do útero"),
  rodar_pp(f_geral, x_C61, pesos_icss_C61) |>
    filter(cancer == "Próstata") |>
    mutate(sex = "male")
) |>
  filter(abs(Tstop - 5) < 1e-8) |>
  select(grupo, cancer, sex, est = r.pp.as, lo = r.pp.as.lo, hi = r.pp.as.hi) |>
  # estratos sem informação suficiente (ex.: mama masculina no privado)
  filter(est < 1) |>
  mutate(cancer = as.character(cancer), grupo = as.character(grupo))

# Pohar-Perme não padronizada por estádio (análise exploratória)
message("  Pohar-Perme por estádio (não padronizada)...")
ns_estadio <- tryCatch({
  st <- popEpi::survtab(
    Surv(time = fot, event = lex.Xst) ~ grupo + cancer + estadio,
    data           = x_all,
    surv.type      = "surv.rel",
    relsurv.method = "pp",
    breaks         = list(fot = seq(0, 5, 1 / 12)),
    pophaz         = pophaz
  )
  as_tibble(as.data.frame(st)) |>
    filter(abs(Tstop - 5) < 1e-8) |>
    select(grupo, cancer, estadio, est = r.pp, lo = r.pp.lo, hi = r.pp.hi) |>
    mutate(across(c(grupo, cancer, estadio), as.character))
}, error = function(e) { message("    falhou: ", conditionMessage(e)); NULL })

# Distribuição etária da coorte vs. pesos ICSS
dist_idade_icss <- bind_rows(
  as.data.frame(x) |> mutate(agegr = as.character(agegr)),
  as.data.frame(x_C61) |> mutate(agegr = as.character(agegr))
) |>
  count(cancer, grupo, agegr) |>
  group_by(cancer, grupo) |>
  mutate(p = n / sum(n)) |>
  ungroup() |>
  mutate(cancer = as.character(cancer), grupo = as.character(grupo))

# =============================================================================
# 7. Comparação internacional (SEER e Nordcan 2.0)
# =============================================================================
ler_seer <- function(arquivo, sexo) {
  read.csv(arquivo, skip = 4, nrows = 5, check.names = FALSE) |>
    transmute(
      cancer   = `Cancer Site`,
      est      = as.numeric(`5-Year Relative Survival (%)`) / 100,
      lo       = as.numeric(`Lower 95% C.I.`) / 100,
      hi       = as.numeric(`Upper 95% C.I.`) / 100,
      pais     = "EUA",
      sex      = sexo
    ) |>
    filter(cancer != "All Cancer Sites Combined", !is.na(est))
}

ler_nordcan <- function(arquivo, sexo) {
  read_excel(arquivo, sheet = "5-years") |>
    rename(cancer = Label) |>
    pivot_longer(-cancer, names_to = "pais", values_to = "valor") |>
    extract(valor, into = c("est", "lo", "hi"),
            regex = "([0-9.]+)\\[([0-9.]+)-([0-9.]+)\\]", convert = TRUE) |>
    mutate(across(c(est, lo, hi), ~ .x / 100), sex = sexo)
}

internacional <- bind_rows(
  ns_sexo |> mutate(pais = paste("Brasil -", grupo)) |> select(-grupo),
  ler_seer(arq$seer_f, "female"),
  ler_seer(arq$seer_m, "male"),
  ler_nordcan(arq$nord_f, "female"),
  ler_nordcan(arq$nord_m, "male")
) |>
  mutate(
    cancer = case_when(
      cancer %in% c("Colorretal", "Colorectal", "Colon and Rectum (including Appendix)") ~ "Colorretal",
      cancer %in% c("Cervix uteri", "Cervix Uteri", "Colo do útero") ~ "Colo do útero",
      cancer %in% c("Breast", "Mama") ~ "Mama",
      cancer %in% c("Lung", "Lung and Bronchus", "Pulmão") ~ "Pulmão",
      cancer %in% c("Prostate", "Próstata") ~ "Próstata",
      TRUE ~ NA_character_
    ),
    pais = recode(pais, Denmark = "Dinamarca", Finland = "Finlândia",
                  Norway = "Noruega", Sweden = "Suécia", Iceland = "Islândia"),
    sexo = if_else(sex == "male", "Masculino", "Feminino"),
    fonte = case_when(
      str_detect(pais, "Brasil") ~ "RHC/FOSP 2015-2019 (Pohar-Perme, ICSS)",
      pais == "EUA" ~ "SEER 21, 2016-2022 (sobrevida relativa)",
      TRUE ~ "Nordcan 2.0, 2015-2019 (Pohar-Perme, ICSS)"
    )
  ) |>
  filter(!is.na(cancer), pais != "Faroe Islands", !is.na(est),
         !(cancer == "Mama" & sexo == "Masculino")) |>
  mutate(pais = factor(pais, levels = ordem_paises),
         cancer = factor(cancer, levels = ordem_cancer)) |>
  select(cancer, sexo, pais, est, lo, hi, fonte)

# =============================================================================
# 8. Tábuas de mortalidade - resumo
# =============================================================================
tabuas_resumo <- tabuas |>
  transmute(ano = as.integer(year),
            sexo = if_else(sex == "male", "Masculino", "Feminino"),
            idade = as.integer(age), qx, mx_central = Dx / Lx, ex)

# =============================================================================
# 9. Salvar
# =============================================================================
resultados <- list(
  gerado_em      = Sys.time(),
  versao_r       = R.version.string,
  versao_popepi  = as.character(packageVersion("popEpi")),
  fluxo          = fluxo,
  ultinfo_dist   = ultinfo_dist,
  estadio_bruto  = estadio_bruto,
  desc           = desc,
  km_tab         = km_tab,
  km_estadio     = km_estadio,
  km_curvas      = km_curvas,
  seguimento     = seguimento,
  seg_reverso    = seg_reverso,
  ns_curvas      = ns_curvas,
  ns_5anos       = ns_5anos,
  ns_1ano        = ns_1ano,
  ns_sens_tabua  = ns_sens_tabua,
  ns_sexo        = ns_sexo,
  ns_estadio     = ns_estadio,
  pesos_icss     = pesos_tab,
  dist_idade_icss = dist_idade_icss,
  internacional  = internacional,
  tabuas         = tabuas_resumo,
  periodo_tabuas = range(tabuas$year),
  periodo_seg    = range(coorte_ns_base$DTULTINFO, na.rm = TRUE)
)

saveRDS(resultados, arq_resultados)
message("Resultados salvos em ", arq_resultados)

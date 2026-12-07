library(tidyverse)

rhc = foreign::read.dbf("C:\\Users\\andre\\OneDrive - FUNDACAO PIO XII\\01_base_dados\\RHC_FOSP\\FOSP_dados_RHC_2026_04\\RHC_2000_2025_GERAL.DBF")

dados_surv <- rhc |> filter(ANODIAG >= 2015,
                            ANODIAG <= 2019,
                              TOPOGRUP %in% c("C18", "C19", "C20","C34","C50","C53","C61"),
                              !(TOPOGRUP == "C61" & SEXO == 2),
                              !(TOPOGRUP == "C53" & SEXO == 1)) |>
  select(DTDIAG,TOPOGRUP,SEXO,IDADE,ECGRUP,ULTINFO,DTULTINFO,DSCINST,CATEATEND,ESCOLARI)


openxlsx::write.xlsx(dados_surv,'dados/processados/dados_rhc_filtrado.xlsx')

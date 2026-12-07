# Relatório: Sobrevida por câncer — Brasil (Público x Privado) e países de alta renda

Livro Quarto que reúne e reproduz a análise dos scripts em `../scripts/`.

## Como renderizar

```bash
quarto render              # HTML + Word (+ PDF, se o TinyTeX estiver atualizado)
quarto render --to html    # só HTML
```

- O `pre-render` executa `R/00_preparar_dados.R`, que lê os dados de
  `../dados/` (`brutos/` e `processados/`) e salva `dados/resultados.rds`.
  Ele só recalcula (~2 min) se algum arquivo de entrada mudar.
- Outro caminho de dados: defina a variável de ambiente `SOBREVIDA_INPUT`.
- Para forçar o recálculo: apague `dados/resultados.rds`.
- PDF: requer TinyTeX atualizado (`quarto install tinytex`).

## Estrutura

| Arquivo | Conteúdo |
|---|---|
| `index.qmd` | Sumário executivo |
| `conceitos.qmd` | Sobrevida líquida e tábuas de mortalidade |
| `objetivo.qmd` | Objetivos |
| `metodologia.qmd` | Fontes, população, métodos, software |
| `resultados-brasil.qmd` | SUS x privado: sociodemográficos e clínicos |
| `resultados-paises.qmd` | Brasil x países de alta renda |
| `limitacoes.qmd` | Limitações |
| `anexo.qmd` | Curvas KM, tabelas complementares, sensibilidade, scripts |
| `R/config.R` | Caminhos, paleta e funções auxiliares |
| `R/00_preparar_dados.R` | Todo o cálculo (filtros, Kaplan-Meier, Pohar-Perme, SEER/Nordcan) |

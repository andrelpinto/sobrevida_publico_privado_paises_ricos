## Estrutura de pastas

```
├── dados/                 (fora do git: contém registros individuais do RHC)
│   ├── brutos/            baixados de fontes externas; não editar à mão
│   │   ├── ibge/          tábuas completas de mortalidade 2017-2020
│   │   ├── seer/          sobrevida relativa em 5 anos, EUA (2016-2022)
│   │   └── nordcan/       sobrevida líquida em 5 anos, países nórdicos (2015-2019)
│   └── processados/       gerados pelos scripts 01-03; podem ser recriados
├── output/                (fora do git) figuras e tabelas geradas pelos scripts
├── scripts/               análise, na ordem de execução (01 → 05)
└── relatorio_livro/       livro Quarto com o relatório final (lê de dados/)
```

A base do RHC/FOSP (`RHC_2000_2025_GERAL.DBF`) fica fora do projeto, em
`01_base_dados/RHC_FOSP/`, e é lida pelos scripts `01` e `05`.

Os scripts usam caminhos relativos à **raiz do projeto**: rode-os com o
diretório de trabalho nesta pasta.
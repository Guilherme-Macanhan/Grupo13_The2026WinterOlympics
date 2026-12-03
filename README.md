# Milão-Cortina 2026: desempenho por país, esporte e modalidade

Trabalho da disciplina CE302 - Elementos de Programação para Estatística (UFPR).

## Integrantes

- Guilherme Macanhan
- Nicolas Kohler
- Anthony Bittencourt
- Rafael Lelinks
- Gabriel Carvalho

## Banco de dados

The 2026 Winter Olympics (TidyTuesday 2026, semana 6, 10/02/2026)

## Links

- Aplicativo Shiny: https://macanhan.shinyapps.io/olimpiadas-inverno-2026/
- Vídeo de apresentação: https://youtu.be/F5H7GzUfTAc
- Relatório: `relatorio/relatorio.html`

## Sobre o projeto

Analisamos os resultados dos Jogos Olímpicos de Inverno de 2026 a partir do pódio dos 116 eventos. No relatório olhamos a concentração das medalhas, como o ranking muda com o critério, a proporção de ouros (binomial), o total de medalhas por país (Poisson) e a especialização dos países. O aplicativo mostra essas análises de forma interativa e tem mais algumas abas (disciplinas, gênero, continentes e um comparador de países).

## Arquivos

- `app.R`: interface e servidor do aplicativo
- `R/utils.R`: leitura dos dados e funções
- `R/componentes.R`: partes da interface usadas em várias abas
- `R/textos.R`: textos explicativos e glossário
- `www/estilo.css`: estilo do app
- `dados/`: os três arquivos CSV
- `relatorio/`: relatório em Quarto e referências
- `deploy.R`: publicação no shinyapps.io

## Dados

- `eventos_2026.csv`: 116 linhas, uma por evento
- `medalhas_2026.csv`: 349 linhas, uma por medalha
- `paises_2026.csv`: 30 linhas, uma por país

Fonte: TidyTuesday 2026, semana 6 (The 2026 Winter Olympics). Os resultados foram conferidos com o Olympedia e a Wikipédia/COI. Os Atletas Individuais Neutros (AIN) não entram no quadro oficial, então ficaram fora das análises por país.

## Como rodar

```r
install.packages(c("shiny", "bslib", "DT", "plotly", "dplyr", "tidyr",
                   "readr", "ggplot2", "scales"))
shiny::runApp()
```

Obs.: os gráficos interativos (`ggplotly`) apresentaram erro com o ggplot2 4.x, por isso usamos o ggplot2 3.5.2:

```r
install.packages("https://cran.r-project.org/src/contrib/Archive/ggplot2/ggplot2_3.5.2.tar.gz",
                 repos = NULL, type = "source")
```

Para o relatório, instale também `tidyverse`, `knitr` e `ggrepel`, abra `relatorio/relatorio.qmd` no RStudio e clique em **Render**.

## Declaração de uso de IA

Usamos o assistente Claude como apoio na escrita e revisão do código e dos textos do relatório e do aplicativo. Todo o conteúdo foi revisado pelo grupo.

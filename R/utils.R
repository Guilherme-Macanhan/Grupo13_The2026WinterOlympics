# utils.R - leitura dos dados e funções usadas no app
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(scales)

# leitura dos dados
paises   <- read_csv("dados/paises_2026.csv",   show_col_types = FALSE)
eventos  <- read_csv("dados/eventos_2026.csv",  show_col_types = FALSE)
medalhas <- read_csv("dados/medalhas_2026.csv", show_col_types = FALSE)

# tira os atletas neutros (AIN), que não entram no quadro oficial
of      <- paises   %>% filter(oficial_coi == 1)
long_of <- medalhas %>% filter(noc != "AIN")
long_e  <- long_of  %>% left_join(select(paises, noc, pais, continente), by = "noc")

N_DISC   <- n_distinct(eventos$disciplina)
N_EVENTO <- nrow(eventos)
TIPOS    <- c("ouro", "prata", "bronze")
CONTINENTES <- c("Europa", "Américas", "Ásia", "Oceania")

# países em ordem de total de medalhas (usado nos seletores)
PAISES_ORD <- of %>% arrange(desc(total), desc(ouro)) %>% pull(pais)

# cores
COR <- list(
  ouro = "#D4AF37", prata = "#A8A9AD", bronze = "#B0713B",
  azul = "#1f4e79", azul_claro = "#6fa3d0", vermelho = "#c0392b",
  cinza = "#6b7280", fundo = "#f4f8fb"
)
COR_MEDALHA <- c(ouro = COR$ouro, prata = COR$prata, bronze = COR$bronze)
COR_CONT <- c(Europa = "#1f4e79", `Américas` = "#c0392b", `Ásia` = "#2e8b57",
              Oceania = "#e08e0b", Neutro = "#6b7280")

tema_app <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(face = "bold", colour = COR$azul),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      legend.title     = element_blank()
    )
}

# formatação de números com vírgula
num <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = ".")
pct <- function(x, d = 1) paste0(num(100 * x, d), "%")
fp  <- function(p) ifelse(p < 0.001, "< 0,001", num(p, 3))

# índice de Gini
gini_fun <- function(x) {
  x <- sort(x); n <- length(x)
  2 * sum(x * seq_len(n)) / (n * sum(x)) - (n + 1) / n
}

# critérios de ranking
CRITERIOS <- c("Oficial (ouros, depois pratas e bronzes)" = "oficial",
               "Total de medalhas"                        = "total",
               "Pontuação 3-2-1"                          = "pontos")

adiciona_posicoes <- function(df) {
  df %>% mutate(
    pontos     = 3 * ouro + 2 * prata + bronze,
    pos_oficial = rank(-(ouro * 1e6 + prata * 1e3 + bronze), ties.method = "min"),
    pos_total   = rank(-total,  ties.method = "min"),
    pos_pontos  = rank(-pontos, ties.method = "min")
  )
}
ranks <- adiciona_posicoes(of)
# confere se bate com o ranking oficial
stopifnot(all(ranks$pos_oficial == ranks$ranking_oficial))

# matriz evento x país, usada no bootstrap
matriz_evento_pais <- function(tipo = "total") {
  d <- if (tipo == "total") long_of else filter(long_of, medalha == tipo)
  m <- d %>% count(id_evento, noc) %>%
    pivot_wider(names_from = noc, values_from = n, values_fill = 0)
  m <- left_join(tibble(id_evento = eventos$id_evento), m, by = "id_evento") %>%
    mutate(across(-id_evento, ~ replace_na(.x, 0)))
  as.matrix(m[, -1, drop = FALSE])
}

FONTE <- "Fonte: TidyTuesday 2026 (semana 6), conferido com Olympedia e Wikipédia/COI. Elaboração do grupo."

# tabelas em português
DT_PT <- list(
  language = list(
    search = "Buscar:", lengthMenu = "Mostrar _MENU_ linhas",
    info = "Mostrando _START_ a _END_ de _TOTAL_", infoEmpty = "Sem registros",
    zeroRecords = "Nenhum registro encontrado",
    paginate = list(previous = "Anterior", `next` = "Próximo")
  ),
  pageLength = 10, dom = "ftip"
)

# funções para montar os textos
lista <- function(x) {  # junta nomes: "A, B e C"
  x <- as.character(x); n <- length(x)
  if (n <= 1) return(x)
  paste0(paste(x[-n], collapse = ", "), " e ", x[n])
}
classe_gini <- function(g) if (g < 0.3) "baixa" else if (g < 0.5) "moderada" else "alta"
classe_cor  <- function(r) {
  r <- abs(r)
  if (r >= 0.9) "muito alta" else if (r >= 0.7) "alta" else if (r >= 0.4) "moderada" else "baixa"
}
NOME_TIPO <- c(total = "todas as medalhas", ouro = "ouros", prata = "pratas", bronze = "bronzes")

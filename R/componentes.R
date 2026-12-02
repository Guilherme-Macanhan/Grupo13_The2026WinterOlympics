# componentes.R - pedaços de interface usados em várias abas
library(shiny)
library(bslib)

# título da aba e a pergunta
cabeca <- function(titulo, pergunta) {
  div(class = "cabeca", tags$h3(titulo), tags$p(class = "pergunta", pergunta))
}

# caixa que abre com a explicação da análise
entenda <- function(responde, como, interpretar, tecnico = NULL) {
  accordion(open = FALSE,
    accordion_panel("Entenda esta análise (clique para abrir)", icon = icon("lightbulb"),
      tags$p(tags$b("O que responde: "), responde),
      tags$p(tags$b("Como funciona: "), como),
      tags$p(tags$b("Como interpretar: "), interpretar),
      if (!is.null(tecnico)) tags$p(class = "tecnico", tags$b("Detalhe técnico: "), tecnico)
    ))
}

# cartão com o resumo que muda com os filtros
leitura <- function(id) {
  card(class = "leitura", card_body(
    div(class = "leitura-titulo", icon("comment-dots"), "Resumo"),
    uiOutput(id)))
}

# texto embaixo do gráfico
como_ler <- function(...) card_footer(class = "como-ler", icon("hand-pointer"), ...)

# ícone de ajuda (aparece ao passar o mouse)
ajuda <- function(texto) tooltip(icon("circle-question", class = "ajuda"), texto)
rotulo <- function(texto, dica) tagList(texto, " ", ajuda(dica))

# botões de exemplo
atalhos <- function(...) div(class = "atalhos", tags$small("Exemplos:"), div(...))
atalho  <- function(id, texto) actionButton(id, texto, class = "btn-sm btn-outline-primary")

# cartão da página inicial que leva para a aba
cartao_nav <- function(valor, icone, titulo, pergunta) {
  div(class = "nav-card",
      onclick = sprintf("Shiny.setInputValue('ir', '%s', {priority: 'event'})", valor),
      div(class = "nav-card-icone", icon(icone)),
      tags$h5(titulo), tags$p(pergunta),
      tags$span(class = "nav-card-seta", "Abrir aba ", icon("arrow-right")))
}

# caixa com um número em destaque
caixa <- function(titulo, valor, icone = NULL, detalhe = NULL) {
  value_box(title = titulo, value = valor, theme = "primary",
            showcase = if (!is.null(icone)) icon(icone), detalhe)
}

# negrito nos textos
b <- function(...) paste0("<b>", paste0(..., collapse = ""), "</b>")

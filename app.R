# app.R - aplicativo Shiny sobre Milão-Cortina 2026
# os arquivos da pasta R/ são carregados automaticamente pelo Shiny
library(shiny)
library(bslib)
library(DT)
library(plotly)

# matrizes para o bootstrap (calcula uma vez só)
MAT <- setNames(lapply(c("total", TIPOS), matriz_evento_pais), c("total", TIPOS))
lider <- of %>% arrange(ranking_oficial) %>% slice(1)

tema_bs <- bs_theme(
  version = 5, bootswatch = "flatly", primary = COR$azul, secondary = COR$ouro,
  base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto",
                              "Helvetica Neue", "Arial", "sans-serif"))

# transforma o ggplot em plotly
plotar <- function(p) {
  ggplotly(p, tooltip = "text") %>%
    layout(legend = list(orientation = "h", y = -0.25)) %>%
    config(displayModeBar = FALSE)
}
# tabela padrão
tabela <- function(df, redondos = NULL, ...) {
  dt <- datatable(df, rownames = FALSE, options = DT_PT, class = "compact stripe hover", ...)
  if (!is.null(redondos)) dt <- formatRound(dt, redondos, 2, dec.mark = ",", mark = ".")
  dt
}
curto <- function(x, n = 4) if (length(x) > n) paste0(paste(x[1:n], collapse = ", "), " e mais ", length(x) - n) else lista(x)
pl <- function(n, um, varios) paste(n, ifelse(n == 1, um, varios))   # plural
corpo <- function(...) div(class = "leitura-corpo", HTML(gsub("< ", "&lt; ", paste0(...), fixed = TRUE)))

# cartões da página inicial
GUIA <- tibble::tribble(
  ~valor, ~icone, ~titulo, ~pergunta,
  "conc", "chart-pie", "Concentração", "As medalhas estão espalhadas ou nas mãos de poucos países?",
  "rank", "ranking-star", "Rankings", "A posição de um país muda conforme o critério usado?",
  "bino", "medal", "Ouros", "Há países que transformam pódios em ouros melhor que os outros?",
  "pois", "dice", "Poisson", "O total de medalhas por país segue uma Poisson?",
  "espec", "bullseye", "Especialização", "Cada país é especialista ou ganha em muitas disciplinas?",
  "disc", "snowflake", "Disciplinas", "Quais disciplinas têm um 'dono' e quais são abertas?",
  "gen", "venus-mars", "Gênero", "Como as medalhas se dividem entre eventos masculinos, femininos e mistos?",
  "cont", "earth-europe", "Continentes", "O tipo de esporte tem relação com o continente?",
  "comp", "people-arrows", "Comparador", "Como dois países se comparam, lado a lado?")

# ---------------- INTERFACE ----------------
ui <- page_navbar(
  id = "abas", title = "Milão-Cortina 2026", theme = tema_bs, fillable = FALSE,
  header = tags$head(tags$link(rel = "stylesheet", href = "estilo.css")),
  footer = div(class = "rodape", FONTE),

  # Aba 1 - Início
  nav_panel(title = tagList(icon("house"), "Início"), value = "inicio",
    div(class = "hero",
        tags$h1("Milão-Cortina 2026"),
        tags$p("Análise dos resultados dos 116 eventos dos Jogos Olímpicos de Inverno de 2026. ",
               "Use as abas para ver cada análise.")),
    layout_columns(fill = FALSE,
      caixa("Eventos disputados", N_EVENTO, "flag-checkered"),
      caixa("Disciplinas", N_DISC, "snowflake"),
      caixa("Países medalhistas", nrow(of), "globe"),
      caixa("Líder do quadro", lider$pais, "trophy", paste0(lider$ouro, " ouros, ", lider$total, " medalhas"))),

    tags$h4(class = "secao", "Por onde começar?"),
    tags$p("Cada aba responde a uma pergunta. Clique em um cartão para abrir a aba."),
    do.call(layout_columns, c(list(col_widths = c(4, 4, 4), fill = FALSE),
      lapply(seq_len(nrow(GUIA)), function(i)
        cartao_nav(GUIA$valor[i], GUIA$icone[i], GUIA$titulo[i], GUIA$pergunta[i])))),

    tags$h4(class = "secao", "Como usar o aplicativo"),
    div(class = "passos",
      div(class = "passo", div(class = "passo-num", "1"), tags$h6("Escolha os filtros"),
          tags$p("Use o painel à esquerda de cada aba. Os botões de exemplo já preenchem alguns filtros.")),
      div(class = "passo", div(class = "passo-num", "2"), tags$h6("Leia o resumo"),
          tags$p("O cartão \"Resumo\" explica o resultado e muda junto com os filtros.")),
      div(class = "passo", div(class = "passo-num", "3"), tags$h6("Veja os detalhes"),
          tags$p("Abra \"Entenda esta análise\", passe o mouse nos gráficos e ordene ou busque nas tabelas."))),

    tags$h4(class = "secao", "Quadro de medalhas interativo"),
    txt_inicio,
    layout_sidebar(
      sidebar = sidebar(width = 290,
        radioButtons("i_crit", rotulo("Como ordenar os países?", "O COI ordena por ouros; os outros critérios mostram como o ranking mudaria."), choices = CRITERIOS),
        sliderInput("i_n", "Quantos países mostrar?", min = 5, max = 29, value = 15, step = 1),
        checkboxGroupInput("i_cont", "Quais continentes incluir?", choices = CONTINENTES, selected = CONTINENTES),
        radioButtons("i_cor", "Colorir as barras por", choices = c("Tipo de medalha" = "medalha", "Continente" = "continente"))
      ),
      leitura("i_leitura"),
      card(card_header("Medalhas por país"), plotlyOutput("i_plot", height = "480px"),
           como_ler("Cada barra é um país. Passe o mouse para ver os valores. Em \"Continente\", cada país tem uma cor única e o comprimento mostra o total.")),
      card(card_header("Quadro de medalhas"), DTOutput("i_tab"))
    ),

    tags$h4(class = "secao", "Glossário rápido"),
    do.call(accordion, c(list(open = FALSE),
      lapply(names(GLOSSARIO), function(n) accordion_panel(n, GLOSSARIO[[n]])))),

    tags$h4(class = "secao", "Sobre os dados"),
    card(card_body(
      tags$p("Os dados são do banco ", tags$b("The 2026 Winter Olympics"), " do TidyTuesday 2026 (semana 6) e foram conferidos com o Olympedia e o medalheiro oficial (Wikipédia/COI): ",
             "as medalhas somadas por evento coincidem com o quadro oficial em todos os países."),
      tags$ul(
        tags$li("Os Atletas Individuais Neutros (AIN) não constam no medalheiro oficial e ficam fora das análises por país."),
        tags$li("Em provas por equipe, cada país conta uma medalha, independentemente do número de atletas."),
        tags$li("Houve empates em 3 eventos, por isso os totais de pratas (117) e bronzes (115) diferem de 116."),
        tags$li("Os grupos de esportes (Neve, Patinação, Trenós, Equipe no gelo) foram criados pelo grupo.")))),

    tags$h4(class = "secao", "Declaração de uso de IA"),
    card(card_body(
      tags$p("Usamos o assistente Claude como apoio na escrita e revisão do código e dos textos do aplicativo. O conteúdo foi revisado pelo grupo.")))
  ),

  # Aba 2 - Concentração
  nav_panel(title = tagList(icon("chart-pie"), "Concentração"), value = "conc",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("c_med", rotulo("Qual medalha analisar?", "Escolha o total ou um tipo específico."),
                    choices = c("Todas (total)" = "total", "Ouro" = "ouro", "Prata" = "prata", "Bronze" = "bronze")),
        sliderInput("c_topk", rotulo("Quantos países no topo?", "Calcula quanto os k primeiros concentram."), min = 1, max = 10, value = 5, step = 1),
        radioButtons("c_vista", "Tipo de gráfico", choices = c("Curva de Lorenz" = "lorenz", "Participação por país" = "pareto")),
        sliderInput("c_boot", rotulo("Réplicas do bootstrap", "Mais réplicas dão um intervalo mais estável, mas demoram um pouco mais."), min = 200, max = 3000, value = 1000, step = 200),
        atalhos(atalho("c_a1", "Só ouros"), atalho("c_a2", "Todas as medalhas"))
      ),
      cabeca("Concentração das medalhas", "As medalhas estão espalhadas entre muitos países ou nas mãos de poucos?"),
      txt_conc,
      leitura("c_leitura"),
      uiOutput("c_boxes"),
      card(card_header("Distribuição das medalhas entre os países"), plotlyOutput("c_plot", height = "430px"),
           como_ler("Lorenz: quanto mais a curva se afasta da diagonal tracejada, maior a concentração. Participação: barras mostram a fatia de cada país e a linha dourada, o acumulado.")),
      card(card_header("Os 10 países com mais medalhas"), DTOutput("c_tab"))
    )),

  # Aba 3 - Rankings
  nav_panel(title = tagList(icon("ranking-star"), "Rankings"), value = "rank",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("r_a", rotulo("Critério A (eixo x)", "Regra de ordenação usada como ponto de partida."), choices = CRITERIOS, selected = "oficial"),
        selectInput("r_b", rotulo("Critério B (eixo y)", "Regra com a qual o critério A será comparado."), choices = CRITERIOS, selected = "total"),
        sliderInput("r_min", rotulo("Mínimo de medalhas", "Mostra só países com pelo menos esse número de medalhas."), min = 1, max = 25, value = 10, step = 1),
        selectInput("r_dest", "Destacar um país", choices = c("Nenhum", PAISES_ORD)),
        atalhos(atalho("r_a1", "Oficial × Total"), atalho("r_a2", "Oficial × 3-2-1"), atalho("r_a3", "Total × 3-2-1"))
      ),
      cabeca("Sensibilidade do ranking", "A posição de um país depende da regra usada para ordená-lo?"),
      txt_rank,
      leitura("r_leitura"),
      uiOutput("r_boxes"),
      card(card_header("Posição de cada país nos dois critérios"), plotlyOutput("r_plot", height = "470px"),
           como_ler("Cada ponto é um país. Sobre a diagonal: mesma posição nos dois critérios. Acima dela: melhor colocado no critério B. As escalas começam na melhor posição (1º).")),
      card(card_header("Posições por país"), DTOutput("r_tab"))
    )),

  # Aba 4 - Ouros
  nav_panel(title = tagList(icon("medal"), "Ouros"), value = "bino",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        sliderInput("b_min", rotulo("Mínimo de medalhas", "Países com poucas medalhas geram testes pouco informativos."), min = 5, max = 25, value = 10, step = 1),
        selectInput("b_conf", rotulo("Nível de confiança", "Largura dos intervalos: 95% é o padrão."), choices = c("90%" = 0.90, "95%" = 0.95, "99%" = 0.99), selected = 0.95),
        selectInput("b_adj", rotulo("Correção para vários testes", "Evita que resultados 'significativos' apareçam por acaso quando muitos países são testados."),
                    choices = c("Holm" = "holm", "Bonferroni" = "bonferroni", "Benjamini-Hochberg" = "BH", "Nenhuma" = "none")),
        checkboxInput("b_global", "Usar a proporção global de ouros como referência", value = TRUE),
        conditionalPanel("!input.b_global",
          sliderInput("b_p0", "Proporção de referência (p0)", min = 0.10, max = 0.60, value = 0.33, step = 0.01)),
        atalhos(atalho("b_a1", "Só potências (≥ 20)"), atalho("b_a2", "Incluir mais países (≥ 5)"))
      ),
      cabeca("Proporção de ouros: modelo binomial", "Alguns países transformam pódios em ouros melhor do que o esperado, ou é só acaso?"),
      txt_bino,
      leitura("b_leitura"),
      uiOutput("b_boxes"),
      card(card_header("Proporção de ouros entre as medalhas de cada país"), plotlyOutput("b_plot", height = "450px"),
           como_ler("Ponto = proporção observada; traço = intervalo de confiança; linha tracejada = referência. Vermelho: o país difere da referência; azul: compatível com ela.")),
      card(card_header("Resultados dos testes"), DTOutput("b_tab"))
    )),

  # Aba 5 - Poisson
  nav_panel(title = tagList(icon("dice"), "Poisson"), value = "pois",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("po_med", rotulo("O que contar por país?", "Total de medalhas ou um tipo específico (só países com ao menos uma)."),
                    choices = c("Total de medalhas" = "total", "Ouros" = "ouro", "Pratas" = "prata", "Bronzes" = "bronze")),
        sliderInput("po_bw", rotulo("Largura das faixas", "Agrupa países em faixas de medalhas (por exemplo, 1 a 5)."), min = 1, max = 10, value = 5, step = 1),
        checkboxInput("po_exp", "Mostrar o que o modelo de Poisson esperaria", value = TRUE),
        atalhos(atalho("po_a1", "Total de medalhas"), atalho("po_a2", "Só ouros"))
      ),
      cabeca("Total de medalhas: modelo de Poisson", "As contagens parecem 'sorteadas' com a mesma chance para todos, ou são muito desiguais?"),
      txt_pois,
      leitura("po_leitura"),
      uiOutput("po_boxes"),
      card(card_header("Países por faixa de medalhas: observado × esperado"), plotlyOutput("po_plot", height = "420px"),
           como_ler("Barras azuis: quantos países reais caem em cada faixa. Pontos vermelhos: quantos o modelo de Poisson esperaria. Grandes diferenças indicam que o modelo não se ajusta.")),
      card(card_header("Frequências por faixa"), DTOutput("po_tab"))
    )),

  # Aba 6 - Especialização
  nav_panel(title = tagList(icon("bullseye"), "Especialização"), value = "espec",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectizeInput("e_paises", "Quais países comparar?", choices = PAISES_ORD, selected = PAISES_ORD[1:10], multiple = TRUE),
        checkboxGroupInput("e_tipo", "Quais medalhas contar?", choices = TIPOS, selected = TIPOS),
        radioButtons("e_met", "O que mostrar nas células?", choices = c("Número de medalhas" = "n", "% das medalhas do país" = "p")),
        atalhos(atalho("e_a1", "Top 5"), atalho("e_a2", "Países nórdicos"), atalho("e_a3", "Vizinhos da sede"))
      ),
      cabeca("Especialização esportiva", "Cada país é especialista em poucas disciplinas ou ganha em muitas?"),
      txt_espec,
      leitura("e_leitura"),
      card(card_header("Medalhas por país e disciplina"), plotlyOutput("e_plot", height = "520px"),
           como_ler("Cada linha é um país e cada coluna uma disciplina. Quanto mais escura a célula, mais medalhas (ou maior a porcentagem do país).")),
      card(card_header("Índices de especialização"), DTOutput("e_tab"))
    )),

  # Aba 7 - Disciplinas
  nav_panel(title = tagList(icon("snowflake"), "Disciplinas"), value = "disc",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        checkboxGroupInput("d_grupo", "Quais grupos de esportes?", choices = sort(unique(eventos$grupo)), selected = unique(eventos$grupo)),
        selectInput("d_med", "Qual medalha?", choices = c("Todas" = "todas", "Ouro" = "ouro", "Prata" = "prata", "Bronze" = "bronze")),
        sliderInput("d_top", rotulo("Países em destaque", "Quantos países aparecem com cor própria em cada disciplina; o resto vira 'Outros'."), min = 1, max = 6, value = 3, step = 1),
        radioButtons("d_ord", "Ordenar disciplinas por", choices = c("Total de medalhas" = "total", "Concentração (HHI)" = "hhi")),
        atalhos(atalho("d_a1", "Só esportes de gelo"), atalho("d_a2", "Só esportes de neve"), atalho("d_a3", "Todos os grupos"))
      ),
      cabeca("Disciplinas e domínio por país", "Em quais disciplinas poucos países mandam, e em quais a disputa é aberta?"),
      txt_disc,
      leitura("d_leitura"),
      card(card_header("Quem ganha as medalhas de cada disciplina"), plotlyOutput("d_plot", height = "540px"),
           como_ler("Cada barra é uma disciplina, dividida por país. Uma cor dominante indica disciplina com 'dono'; muitas cores e muito cinza indicam disputa aberta.")),
      card(card_header("Resumo por disciplina"), DTOutput("d_tab"))
    )),

  # Aba 8 - Gênero
  nav_panel(title = tagList(icon("venus-mars"), "Gênero"), value = "gen",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("g_pais", "Qual país analisar?", choices = c("Todos os países", PAISES_ORD)),
        checkboxGroupInput("g_tipo", "Quais medalhas contar?", choices = TIPOS, selected = TIPOS),
        sliderInput("g_min", rotulo("Mínimo de medalhas (gráfico da direita)", "Países com poucas medalhas dão porcentagens instáveis."), min = 5, max = 25, value = 10, step = 1),
        atalhos(atalho("g_a1", "Todos os países"), atalho("g_a2", "Itália (sede)"), atalho("g_a3", "Brasil"))
      ),
      cabeca("Gênero e modalidade", "Como as medalhas se dividem entre eventos masculinos, femininos e mistos, e entre provas individuais e de equipe?"),
      txt_gen,
      leitura("g_leitura"),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Gênero do evento × modalidade"), plotlyOutput("g_plot1", height = "380px"),
             como_ler("Barras: nº de medalhas por gênero do evento, separadas entre provas individuais e de equipe/dupla.")),
        card(card_header("% das medalhas em eventos femininos"), plotlyOutput("g_plot2", height = "380px"),
             como_ler("Pontos com intervalo de confiança de 95%. O país escolhido ao lado aparece em vermelho."))),
      card(card_header("Tabela cruzada"), DTOutput("g_tab"))
    )),

  # Aba 9 - Continentes
  nav_panel(title = tagList(icon("earth-europe"), "Continentes"), value = "cont",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        checkboxGroupInput("k_cont", "Quais continentes?", choices = CONTINENTES, selected = CONTINENTES),
        selectInput("k_med", "Qual medalha?", choices = c("Todas" = "todas", "Ouro" = "ouro", "Prata" = "prata", "Bronze" = "bronze")),
        radioButtons("k_base", "Mostrar", choices = c("Número de medalhas" = "n", "Proporção dentro do continente" = "p")),
        atalhos(atalho("k_a1", "Só ouros"), atalho("k_a2", "Europa × Ásia"), atalho("k_a3", "Todos"))
      ),
      cabeca("Esportes e continentes", "O tipo de esporte em que se ganha medalhas tem relação com o continente do país?"),
      txt_cont,
      leitura("k_leitura"),
      uiOutput("k_boxes"),
      card(card_header("Grupos de esportes por continente"), plotlyOutput("k_plot", height = "420px"),
           como_ler("Cada barra é um continente e as cores são os grupos de esportes. Na visão em proporção, barras de alturas iguais facilitam comparar o perfil de cada continente.")),
      card(card_header("Tabela de contingência"), DTOutput("k_tab"))
    )),

  # Aba 10 - Comparador
  nav_panel(title = tagList(icon("people-arrows"), "Comparador"), value = "comp",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("x_a", "País A", choices = PAISES_ORD, selected = "Noruega"),
        selectInput("x_b", "País B", choices = PAISES_ORD, selected = "Estados Unidos"),
        radioButtons("x_eixo", "Comparar por", choices = c("Disciplina" = "disciplina_pt", "Grupo de esportes" = "grupo",
                                                           "Gênero do evento" = "genero", "Individual/Equipe" = "modalidade")),
        atalhos(atalho("x_a1", "Noruega × EUA"), atalho("x_a2", "Itália × Alemanha"), atalho("x_a3", "Brasil × Austrália"))
      ),
      cabeca("Comparador de países", "Como dois países se comparam: onde cada um ganha e em quais eventos?"),
      txt_comp,
      leitura("x_leitura"),
      uiOutput("x_boxes"),
      card(card_header("Medalhas por categoria"), plotlyOutput("x_plot", height = "430px"),
           como_ler("Barras lado a lado: azul para o país A e vermelho para o país B. Categorias com uma só barra são pontos fortes exclusivos de um país.")),
      card(card_header("Todas as medalhas dos dois países"), DTOutput("x_tab"))
    ))
)

# ---------------- SERVIDOR ----------------
server <- function(input, output, session) {

  # clicar no cartão leva para a aba
  observeEvent(input$ir, nav_select("abas", input$ir, session = session))

  # 1. Início
  i_d <- reactive({
    validate(need(length(input$i_cont) > 0, "Selecione ao menos um continente."))
    ranks %>%
      mutate(pos = switch(input$i_crit, oficial = pos_oficial, total = pos_total, pontos = pos_pontos)) %>%
      filter(continente %in% input$i_cont) %>% arrange(pos, desc(total))
  })

  output$i_leitura <- renderUI({
    d <- i_d(); nome <- names(CRITERIOS)[CRITERIOS == input$i_crit]
    corpo("Pelo critério ", b(tolower(nome)), ", o primeiro colocado é ", b(d$pais[1]), " com ",
          b(paste0(d$ouro[1], "-", d$prata[1], "-", d$bronze[1])), " (ouro-prata-bronze), ou seja, ",
          b(pct(d$total[1] / sum(of$total))), " de todas as medalhas oficiais. Nos continentes selecionados há ",
          b(nrow(d)), " países medalhistas, dos quais ", b(sum(d$ouro > 0)), " ganharam ao menos um ouro.")
  })

  output$i_plot <- renderPlotly({
    d <- slice_head(i_d(), n = input$i_n)
    if (input$i_cor == "medalha") {
      long <- d %>% select(pais, ouro, prata, bronze) %>%
        pivot_longer(-pais, names_to = "medalha", values_to = "n") %>%
        mutate(pais = factor(pais, levels = rev(d$pais)), medalha = factor(medalha, levels = c("bronze", "prata", "ouro")),
               text = paste0(pais, ": ", n, " de ", medalha))
      p <- ggplot(long, aes(n, pais, fill = medalha, text = text)) + geom_col() +
        scale_fill_manual(values = COR_MEDALHA, breaks = TIPOS)
    } else {
      d <- d %>% mutate(pais = factor(pais, levels = rev(pais)),
                        text = paste0(pais, " (", continente, ")\n", ouro, " ouros, ", prata, " pratas, ", bronze, " bronzes\nTotal: ", total))
      p <- ggplot(d, aes(total, pais, fill = continente, text = text)) + geom_col() + scale_fill_manual(values = COR_CONT)
    }
    plotar(p + labs(x = "Número de medalhas", y = NULL) + tema_app())
  })

  output$i_tab <- renderDT({
    i_d() %>% transmute(Posição = pos, País = pais, Continente = continente, Ouro = ouro, Prata = prata,
                        Bronze = bronze, Total = total, `Pontos 3-2-1` = pontos) %>% tabela()
  })

  # 2. Concentração
  observeEvent(input$c_a1, updateSelectInput(session, "c_med", selected = "ouro"))
  observeEvent(input$c_a2, updateSelectInput(session, "c_med", selected = "total"))

  c_y <- reactive({ y <- of[[input$c_med]]; y[y > 0] })
  c_boot <- reactive({
    M <- MAT[[input$c_med]]; set.seed(2026)
    g <- replicate(input$c_boot, {
      s <- colSums(M[sample(nrow(M), replace = TRUE), , drop = FALSE]); s <- s[s > 0]
      if (length(s) < 2) NA_real_ else gini_fun(s)
    })
    quantile(g, c(.025, .975), na.rm = TRUE)
  })
  c_topo <- reactive({
    of %>% mutate(n = .data[[input$c_med]]) %>% filter(n > 0) %>% arrange(desc(n), desc(ouro)) %>%
      mutate(part = n / sum(n), acum = cumsum(part))
  })

  output$c_leitura <- renderUI({
    y <- c_y(); ci <- c_boot(); g <- gini_fun(y); k <- min(input$c_topk, length(y)); t <- c_topo()
    corpo("Considerando ", b(NOME_TIPO[input$c_med]), ", o índice de Gini é ", b(num(g, 2)), " (IC 95%: ", num(ci[1], 2), " a ", num(ci[2], 2),
          "), uma concentração ", b(classe_gini(g)), ". Os ", b(k), " primeiros (", lista(t$pais[1:k]), ") ficam com ", b(pct(t$acum[k])),
          " do total; se a divisão fosse igual, seriam só ", b(pct(k / length(y))), ".")
  })

  output$c_boxes <- renderUI({
    y <- c_y(); ci <- c_boot(); k <- min(input$c_topk, length(y))
    layout_columns(fill = FALSE,
      caixa("Índice de Gini", num(gini_fun(y), 3), "scale-balanced", "0 = igualdade; 1 = um país só"),
      caixa("IC 95% (bootstrap)", paste0(num(ci[1], 3), " a ", num(ci[2], 3)), "arrows-left-right"),
      caixa("Herfindahl-Hirschman", num(sum((y / sum(y))^2), 3), "layer-group"),
      caixa(paste0("Participação dos ", k, " primeiros"), pct(c_topo()$acum[k]), "trophy"))
  })

  output$c_plot <- renderPlotly({
    if (input$c_vista == "lorenz") {
      ys <- sort(c_y())
      lor <- tibble(p = (0:length(ys)) / length(ys), L = c(0, cumsum(ys)) / sum(ys)) %>%
        mutate(text = paste0(percent(p, 1), " dos países com menos medalhas detêm ", percent(L, 1), " do total"))
      p <- ggplot(lor, aes(p, L, text = text, group = 1)) +
        geom_abline(slope = 1, intercept = 0, linetype = 2, colour = COR$cinza) +
        geom_line(linewidth = 1, colour = COR$azul) + geom_point(size = 1.5, colour = COR$azul) +
        scale_x_continuous(labels = percent) + scale_y_continuous(labels = percent) +
        labs(x = "Proporção acumulada de países (dos menores para os maiores)", y = "Proporção acumulada de medalhas")
    } else {
      d <- c_topo() %>% slice_head(n = 15) %>% mutate(pais = factor(pais, levels = pais),
        text = paste0(pais, ": ", n, " medalhas (", pct(part), ")\nAcumulado: ", pct(acum)))
      p <- ggplot(d, aes(pais, text = text)) + geom_col(aes(y = part), fill = COR$azul) +
        geom_line(aes(y = acum, group = 1), colour = COR$ouro, linewidth = 1) + geom_point(aes(y = acum), colour = COR$ouro, size = 2) +
        scale_y_continuous(labels = percent) + labs(x = NULL, y = "Participação no total") +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    }
    plotar(p + tema_app() + if (input$c_vista != "lorenz") theme(axis.text.x = element_text(angle = 45, hjust = 1)))
  })

  output$c_tab <- renderDT({
    k <- input$c_topk
    c_topo() %>% slice_head(n = 10) %>%
      transmute(Posição = row_number(), País = pais, Medalhas = n, `% do total` = round(100 * part, 1),
                `% acumulado` = round(100 * acum, 1), `No topo escolhido?` = ifelse(row_number() <= k, "Sim", "Não")) %>% tabela()
  })

  # 3. Rankings
  observeEvent(input$r_a1, { updateSelectInput(session, "r_a", selected = "oficial"); updateSelectInput(session, "r_b", selected = "total") })
  observeEvent(input$r_a2, { updateSelectInput(session, "r_a", selected = "oficial"); updateSelectInput(session, "r_b", selected = "pontos") })
  observeEvent(input$r_a3, { updateSelectInput(session, "r_a", selected = "total");   updateSelectInput(session, "r_b", selected = "pontos") })

  d3 <- reactive({
    ranks %>% filter(total >= input$r_min) %>%
      mutate(pa = switch(input$r_a, oficial = pos_oficial, total = pos_total, pontos = pos_pontos),
             pb = switch(input$r_b, oficial = pos_oficial, total = pos_total, pontos = pos_pontos),
             delta = pa - pb)
  })
  nome_crit <- function(x) names(CRITERIOS)[CRITERIOS == x]

  output$r_leitura <- renderUI({
    d <- d3(); validate(need(nrow(d) >= 3, "Poucos países com esse mínimo de medalhas."))
    if (input$r_a == input$r_b) return(corpo("Os dois critérios escolhidos são iguais, então todos os países ficam sobre a diagonal. Escolha critérios diferentes para ver as mudanças."))
    rho <- cor(d$pa, d$pb, method = "spearman")
    sobe <- d %>% filter(delta > 0) %>% arrange(desc(delta)) %>% slice_head(n = 1)
    cai  <- d %>% filter(delta < 0) %>% arrange(delta) %>% slice_head(n = 1)
    corpo("Entre os ", b(nrow(d)), " países com pelo menos ", input$r_min, " medalhas, os critérios ", b(tolower(nome_crit(input$r_a))), " e ",
          b(tolower(nome_crit(input$r_b))), " concordam de forma ", b(classe_cor(rho)), " (Spearman = ", num(rho, 2), "). ",
          if (nrow(sobe)) paste0("Quem mais ganha ao passar de A para B: ", b(sobe$pais), " (sobe ", sobe$delta, " posições, de ", sobe$pa, "º para ", sobe$pb, "º). ") else "",
          if (nrow(cai)) paste0("Quem mais perde: ", b(cai$pais), " (cai ", abs(cai$delta), " posições, de ", cai$pa, "º para ", cai$pb, "º).") else "")
  })

  output$r_boxes <- renderUI({
    d <- d3(); validate(need(nrow(d) >= 3, "Poucos países com esse mínimo de medalhas."))
    layout_columns(fill = FALSE,
      caixa("Países comparados", nrow(d), "globe"),
      caixa("Spearman (A × B)", num(cor(d$pa, d$pb, method = "spearman"), 3), "chart-line", "1 = mesma ordem"),
      caixa("Kendall (A × B)", num(cor(d$pa, d$pb, method = "kendall"), 3), "chart-line", "1 = mesma ordem"),
      caixa("Países que mudam de posição", sum(d$delta != 0), "arrows-up-down"))
  })

  output$r_plot <- renderPlotly({
    d <- d3(); validate(need(nrow(d) >= 1, "Nenhum país com esse mínimo."))
    d <- d %>% mutate(destaque = pais == input$r_dest)
    p <- ggplot(d, aes(pa, pb, colour = destaque, text = paste0(pais, "\nA: ", pa, "º | B: ", pb, "º"))) +
      geom_abline(slope = 1, intercept = 0, linetype = 2, colour = COR$cinza) +
      geom_point(size = 3) + geom_text(aes(label = pais), size = 3, vjust = -0.9) +
      scale_colour_manual(values = c(`FALSE` = COR$azul, `TRUE` = COR$vermelho), guide = "none") +
      scale_x_reverse() + scale_y_reverse() +
      labs(x = paste("Posição:", nome_crit(input$r_a)), y = paste("Posição:", nome_crit(input$r_b))) + tema_app()
    plotar(p)
  })

  output$r_tab <- renderDT({
    d3() %>% arrange(pa, pb) %>%
      transmute(País = pais, `O-P-B` = paste(ouro, prata, bronze, sep = "-"), `Posição A` = pa, `Posição B` = pb,
                `Posições ganhas em B` = delta) %>% tabela()
  })

  # 4. Ouros (binomial)
  observeEvent(input$b_a1, updateSliderInput(session, "b_min", value = 20))
  observeEvent(input$b_a2, updateSliderInput(session, "b_min", value = 5))

  p0_glob <- sum(of$ouro) / sum(of$total)
  b_res <- reactive({
    p0 <- if (isTRUE(input$b_global)) p0_glob else input$b_p0
    g <- of %>% filter(total >= input$b_min)
    validate(need(nrow(g) >= 2, "Poucos países com esse mínimo de medalhas."))
    lapply(seq_len(nrow(g)), function(i) {
      r <- binom.test(g$ouro[i], g$total[i], p = p0, conf.level = as.numeric(input$b_conf))
      tibble(pais = g$pais[i], ouro = g$ouro[i], total = g$total[i], est = unname(r$estimate),
             lo = r$conf.int[1], hi = r$conf.int[2], p = r$p.value)
    }) %>% bind_rows() %>% mutate(p_adj = p.adjust(p, method = input$b_adj), sig = p_adj < 0.05, p0 = p0)
  })

  output$b_leitura <- renderUI({
    d <- b_res(); s <- d %>% filter(sig); mx <- d %>% arrange(desc(est)) %>% slice(1); mn <- d %>% arrange(est) %>% slice(1)
    corpo("Tomando ", b(pct(d$p0[1])), " como proporção de referência, ",
          if (nrow(s) == 0) paste0(b("nenhum dos ", nrow(d), " países"), " difere significativamente dela. ")
          else paste0(b(nrow(s)), " de ", nrow(d), " países diferem: ", b(lista(s$pais)), ". "),
          "A maior proporção de ouros observada é a de ", b(mx$pais), " (", pct(mx$est), ", ", mx$ouro, " de ", mx$total, ") e a menor, a de ",
          b(mn$pais), " (", pct(mn$est), "). Com poucas medalhas por país, os intervalos ficam largos e é difícil mostrar diferença.")
  })

  output$b_boxes <- renderUI({
    d <- b_res()
    layout_columns(fill = FALSE,
      caixa("Proporção de referência (p0)", pct(d$p0[1]), "bullseye"),
      caixa("Países testados", nrow(d), "globe"),
      caixa("Diferem de p0 (p ajustado < 0,05)", sum(d$sig), "flag-checkered"))
  })

  output$b_plot <- renderPlotly({
    d <- b_res() %>% mutate(pais = reorder(pais, est), situacao = ifelse(sig, "Difere de p0", "Compatível com p0"),
      text = paste0(pais, "\n", ouro, " ouros em ", total, " medalhas\nProporção: ", pct(est), "\nIC: ", pct(lo), " a ", pct(hi), "\np ajustado: ", fp(p_adj)))
    p <- ggplot(d, aes(est, pais, colour = situacao, text = text)) +
      geom_vline(xintercept = d$p0[1], linetype = 2, colour = COR$cinza) + geom_pointrange(aes(xmin = lo, xmax = hi)) +
      scale_colour_manual(values = c("Compatível com p0" = COR$azul, "Difere de p0" = COR$vermelho)) +
      scale_x_continuous(labels = percent, limits = c(0, 1)) + labs(x = "Proporção de ouros entre as medalhas", y = NULL) + tema_app()
    plotar(p)
  })

  output$b_tab <- renderDT({
    b_res() %>% arrange(p) %>%
      transmute(País = pais, Ouros = ouro, Medalhas = total, `Proporção (%)` = round(100 * est, 1),
                `IC inferior (%)` = round(100 * lo, 1), `IC superior (%)` = round(100 * hi, 1),
                `p-valor` = signif(p, 3), `p ajustado` = signif(p_adj, 3), Decisão = ifelse(sig, "Rejeita H0", "Não rejeita H0")) %>% tabela()
  })

  # 5. Poisson
  observeEvent(input$po_a1, updateSelectInput(session, "po_med", selected = "total"))
  observeEvent(input$po_a2, { updateSelectInput(session, "po_med", selected = "ouro"); updateSliderInput(session, "po_bw", value = 2) })

  po_dados <- reactive({
    y <- of[[input$po_med]]; y <- y[y > 0]
    validate(need(length(y) >= 3, "Poucos países com esse tipo de medalha."))
    n <- length(y); lam <- mean(y); s2 <- var(y); D <- (n - 1) * s2 / lam
    fim <- ceiling(max(y) / input$po_bw) * input$po_bw
    cortes <- seq(0, fim, by = input$po_bw)
    rot <- paste0(head(cortes, -1) + 1, ifelse(input$po_bw == 1, "", paste0("-", tail(cortes, -1))))
    obs <- as.integer(table(cut(y, cortes, labels = rot)))
    esp <- n * (ppois(tail(cortes, -1), lam) - ppois(head(cortes, -1), lam)) / (1 - dpois(0, lam))
    list(n = n, lam = lam, s2 = s2, disp = s2 / lam, D = D, p = pchisq(D, df = n - 1, lower.tail = FALSE),
         tab = tibble(faixa = factor(rot, levels = rot), obs = obs, esp = esp))
  })

  output$po_leitura <- renderUI({
    r <- po_dados()
    corpo("Entre os ", b(r$n), " países com ao menos uma medalha (", NOME_TIPO[input$po_med], "), a média é ", b(num(r$lam, 1)),
          " e a variância é ", b(num(r$s2, 1)), ", ", b(num(r$disp, 1), " vezes"), " a média. Teste de dispersão: p ", ifelse(r$p < 0.001, "< 0,001", paste("=", fp(r$p))), ". ",
          if (r$p < 0.05) paste0("<span class='etiqueta-sim'>Poisson rejeitado</span> Ou seja, poucos países ficam com muitas medalhas e muitos ficam com poucas.")
          else "<span class='etiqueta-nao'>Poisson não rejeitado</span> Não há evidência de que a distribuição seja mais desigual do que o modelo de Poisson prevê.")
  })

  output$po_boxes <- renderUI({
    r <- po_dados()
    layout_columns(fill = FALSE,
      caixa("Países na amostra", r$n, "globe"),
      caixa("Média | Variância", paste0(num(r$lam, 1), " | ", num(r$s2, 1)), "calculator"),
      caixa("Índice de dispersão", num(r$disp, 2), "gauge-high", "Poisson: perto de 1"),
      caixa("p-valor do teste", fp(r$p), "flask"))
  })

  output$po_plot <- renderPlotly({
    t <- po_dados()$tab %>% mutate(text = paste0("Faixa ", faixa, "\nObservado: ", obs, " países\nEsperado: ", num(esp, 1)))
    p <- ggplot(t, aes(faixa, text = text)) + geom_col(aes(y = obs), fill = COR$azul, alpha = .85)
    if (isTRUE(input$po_exp)) p <- p + geom_point(aes(y = esp), colour = COR$vermelho, size = 3) + geom_line(aes(y = esp, group = 1), colour = COR$vermelho)
    plotar(p + labs(x = "Medalhas do país (faixas)", y = "Número de países") + tema_app())
  })

  output$po_tab <- renderDT({
    po_dados()$tab %>% transmute(Faixa = as.character(faixa), Observado = obs, Esperado = esp, `(O-E)²/E` = (obs - esp)^2 / esp) %>%
      tabela(redondos = c("Esperado", "(O-E)²/E"))
  })

  # 6. Especialização
  observeEvent(input$e_a1, updateSelectizeInput(session, "e_paises", selected = PAISES_ORD[1:5]))
  observeEvent(input$e_a2, updateSelectizeInput(session, "e_paises", selected = c("Noruega", "Suécia", "Finlândia", "Dinamarca")))
  observeEvent(input$e_a3, updateSelectizeInput(session, "e_paises", selected = c("Itália", "Suíça", "Áustria", "França", "Eslovênia")))

  e_base <- reactive({
    validate(need(length(input$e_paises) > 0, "Selecione ao menos um país."), need(length(input$e_tipo) > 0, "Selecione ao menos um tipo de medalha."))
    long_e %>% filter(pais %in% input$e_paises, medalha %in% input$e_tipo)
  })
  e_ind <- reactive({
    e_base() %>% count(pais, disciplina_pt) %>% group_by(pais) %>%
      summarise(total = sum(n), top_disc = disciplina_pt[which.max(n)], share = max(n) / sum(n), ndisc = n(),
                H = pmax(0, -sum((n / sum(n)) * log(n / sum(n))) / log(N_DISC)), .groups = "drop")
  })

  output$e_leitura <- renderUI({
    d <- e_ind(); mx <- d %>% arrange(desc(share)) %>% slice(1); mn <- d %>% arrange(desc(H)) %>% slice(1)
    if (nrow(d) == 1) return(corpo(b(mx$pais), " tem ", b(pl(mx$total, "medalha", "medalhas")), " em ", b(pl(mx$ndisc, "disciplina", "disciplinas")), "; ", b(pct(mx$share)),
                                   " delas em ", b(mx$top_disc), " (entropia ", num(mx$H, 2), ")."))
    corpo("Entre os ", b(nrow(d)), " países selecionados, o mais ", b("especializado"), " é ", b(mx$pais), ": ", b(pct(mx$share)),
          " das medalhas vêm de ", b(mx$top_disc), ". O mais ", b("diversificado"), " é ", b(mn$pais), ", com medalhas em ", b(pl(mn$ndisc, "disciplina", "disciplinas")),
          " (entropia ", b(num(mn$H, 2)), ", numa escala de 0 a 1).")
  })

  output$e_plot <- renderPlotly({
    d <- e_base() %>% count(pais, disciplina_pt) %>%
      complete(pais = input$e_paises, disciplina_pt = unique(long_e$disciplina_pt), fill = list(n = 0)) %>%
      group_by(pais) %>% mutate(prop = n / max(sum(n), 1)) %>% ungroup() %>%
      mutate(valor = if (input$e_met == "n") n else 100 * prop, pais = factor(pais, levels = rev(input$e_paises)),
             text = paste0(pais, " | ", disciplina_pt, "\n", n, " medalhas (", num(100 * prop, 0), "% do país)"))
    p <- ggplot(d, aes(disciplina_pt, pais, fill = valor, text = text)) + geom_tile(colour = "white") +
      scale_fill_gradient(low = "#f4f8fb", high = COR$azul, name = if (input$e_met == "n") "Medalhas" else "% do país") +
      labs(x = NULL, y = NULL) + tema_app() + theme(axis.text.x = element_text(angle = 55, hjust = 1))
    plotar(p) %>% layout(legend = list(orientation = "h", y = -0.6))
  })

  output$e_tab <- renderDT({
    e_ind() %>% transmute(País = pais, Medalhas = total, `Disciplina principal` = top_disc, `% na principal` = round(100 * share, 1),
                          `Disciplinas com medalha` = ndisc, `Entropia (0-1)` = H) %>%
      arrange(desc(`% na principal`)) %>% tabela(redondos = "Entropia (0-1)")
  })

  # 7. Disciplinas
  observeEvent(input$d_a1, updateCheckboxGroupInput(session, "d_grupo", selected = c("Patinação", "Trenós", "Equipe no gelo")))
  observeEvent(input$d_a2, updateCheckboxGroupInput(session, "d_grupo", selected = "Neve"))
  observeEvent(input$d_a3, updateCheckboxGroupInput(session, "d_grupo", selected = unique(eventos$grupo)))

  d7_base <- reactive({
    validate(need(length(input$d_grupo) > 0, "Selecione ao menos um grupo de esportes."))
    d <- long_e %>% filter(grupo %in% input$d_grupo)
    if (input$d_med != "todas") d <- d %>% filter(medalha == input$d_med)
    validate(need(nrow(d) > 0, "Sem medalhas nessa seleção.")); d
  })
  d7_res <- reactive({
    d7_base() %>% count(disciplina_pt, pais) %>% group_by(disciplina_pt) %>%
      summarise(Medalhas = sum(n), Países = n(), Líder = pais[which.max(n)], share = max(n) / sum(n), HHI = sum((n / sum(n))^2), .groups = "drop")
  })

  output$d_leitura <- renderUI({
    r <- d7_res(); mx <- r %>% arrange(desc(HHI)) %>% slice(1); mn <- r %>% arrange(HHI) %>% slice(1)
    corpo("A disciplina com medalhas mais ", b("concentradas"), " é ", b(mx$disciplina_pt), " (HHI ", num(mx$HHI, 2), "): ", b(mx$Líder),
          " fica com ", b(pct(mx$share)), " das ", mx$Medalhas, " medalhas. A mais ", b("aberta"), " é ", b(mn$disciplina_pt),
          ", com ", b(mn$Países), " países diferentes no pódio (HHI ", num(mn$HHI, 2), ").")
  })

  output$d_plot <- renderPlotly({
    cont <- d7_base() %>% count(disciplina_pt, pais)
    d <- cont %>% group_by(disciplina_pt) %>% arrange(desc(n), pais, .by_group = TRUE) %>%
      mutate(rk = row_number(), pais_lab = ifelse(rk <= input$d_top, pais, "Outros")) %>% ungroup() %>%
      group_by(disciplina_pt, pais_lab) %>% summarise(n = sum(n), .groups = "drop")
    ord <- cont %>% group_by(disciplina_pt) %>% summarise(t = sum(n), h = sum((n / sum(n))^2))
    ordem <- if (input$d_ord == "total") ord$disciplina_pt[order(ord$t)] else ord$disciplina_pt[order(ord$h)]
    lv <- c(setdiff(unique(d$pais_lab), "Outros"), "Outros")
    cores <- c(setNames(hue_pal(h = c(15, 375), l = 55, c = 80)(length(lv) - 1), lv[-length(lv)]), Outros = "#cfd4da")
    d <- d %>% mutate(disciplina_pt = factor(disciplina_pt, levels = ordem), pais_lab = factor(pais_lab, levels = rev(lv)),
                      text = paste0(disciplina_pt, "\n", pais_lab, ": ", n, " medalhas"))
    p <- ggplot(d, aes(n, disciplina_pt, fill = pais_lab, text = text)) + geom_col() + scale_fill_manual(values = cores) +
      labs(x = "Número de medalhas", y = NULL) + tema_app()
    plotar(p) %>% layout(legend = list(orientation = "h", y = -0.2))
  })

  output$d_tab <- renderDT({
    ev <- eventos %>% filter(grupo %in% input$d_grupo) %>% count(disciplina_pt, name = "Eventos")
    d7_res() %>% left_join(ev, by = "disciplina_pt") %>%
      transmute(Disciplina = disciplina_pt, Eventos, Medalhas, Países, Líder, `% do líder` = round(100 * share, 1), HHI) %>%
      arrange(desc(HHI)) %>% tabela(redondos = "HHI")
  })

  # 8. Gênero
  observeEvent(input$g_a1, updateSelectInput(session, "g_pais", selected = "Todos os países"))
  observeEvent(input$g_a2, updateSelectInput(session, "g_pais", selected = "Itália"))
  observeEvent(input$g_a3, updateSelectInput(session, "g_pais", selected = "Brasil"))

  g_base <- reactive({
    validate(need(length(input$g_tipo) > 0, "Selecione ao menos um tipo de medalha."))
    d <- long_e %>% filter(medalha %in% input$g_tipo)
    if (input$g_pais != "Todos os países") d <- d %>% filter(pais == input$g_pais)
    validate(need(nrow(d) > 0, "Sem medalhas nessa seleção.")); d
  })

  output$g_leitura <- renderUI({
    d <- g_base(); n <- nrow(d); sh <- function(x) pct(mean(x))
    corpo(b(input$g_pais), ": ", b(n), " medalhas na seleção. ", b(sh(d$genero == "Feminino")), " em eventos femininos, ",
          b(sh(d$genero == "Masculino")), " em masculinos e ", b(sh(d$genero == "Misto")), " em mistos; ",
          b(sh(d$modalidade == "Equipe/Dupla")), " vieram de provas por equipe ou dupla.")
  })

  output$g_plot1 <- renderPlotly({
    d <- g_base() %>% count(genero, modalidade) %>% mutate(text = paste0(genero, " | ", modalidade, ": ", n, " medalhas"))
    p <- ggplot(d, aes(genero, n, fill = modalidade, text = text)) + geom_col(position = "dodge") +
      scale_fill_manual(values = c(Individual = COR$azul, `Equipe/Dupla` = COR$ouro)) + labs(x = NULL, y = "Número de medalhas") + tema_app()
    plotar(p)
  })

  output$g_plot2 <- renderPlotly({
    d <- long_e %>% filter(medalha %in% input$g_tipo) %>% group_by(pais) %>%
      summarise(fem = sum(genero == "Feminino"), n = n(), .groups = "drop") %>% filter(n >= input$g_min)
    validate(need(nrow(d) >= 1, "Nenhum país com esse mínimo de medalhas."))
    ci <- t(mapply(function(x, n) prop.test(x, n, correct = FALSE)$conf.int, d$fem, d$n))
    d <- d %>% mutate(est = fem / n, lo = ci[, 1], hi = ci[, 2], destaque = pais == input$g_pais, pais = reorder(pais, est),
                      text = paste0(pais, "\n", fem, " de ", n, " medalhas em eventos femininos (", pct(est), ")"))
    p <- ggplot(d, aes(est, pais, colour = destaque, text = text)) + geom_pointrange(aes(xmin = lo, xmax = hi)) +
      scale_colour_manual(values = c(`FALSE` = COR$azul, `TRUE` = COR$vermelho), guide = "none") +
      scale_x_continuous(labels = percent, limits = c(0, 1)) + labs(x = "% das medalhas em eventos femininos", y = NULL) + tema_app()
    plotar(p)
  })

  output$g_tab <- renderDT({
    g_base() %>% count(genero, modalidade) %>% mutate(`% do total` = round(100 * n / sum(n), 1)) %>%
      rename(Gênero = genero, Modalidade = modalidade, Medalhas = n) %>% tabela()
  })

  # 9. Continentes
  observeEvent(input$k_a1, updateSelectInput(session, "k_med", selected = "ouro"))
  observeEvent(input$k_a2, updateCheckboxGroupInput(session, "k_cont", selected = c("Europa", "Ásia")))
  observeEvent(input$k_a3, { updateCheckboxGroupInput(session, "k_cont", selected = CONTINENTES); updateSelectInput(session, "k_med", selected = "todas") })

  k_base <- reactive({
    validate(need(length(input$k_cont) > 0, "Selecione ao menos um continente."))
    d <- long_e %>% filter(continente %in% input$k_cont)
    if (input$k_med != "todas") d <- d %>% filter(medalha == input$k_med)
    validate(need(nrow(d) > 0, "Sem medalhas nessa seleção.")); d
  })
  k_mat <- reactive({
    t <- k_base() %>% count(grupo, continente) %>% pivot_wider(names_from = continente, values_from = n, values_fill = 0)
    m <- as.matrix(t[, -1, drop = FALSE]); rownames(m) <- t$grupo; m
  })
  k_teste <- reactive({
    m <- k_mat(); if (ncol(m) < 2 || nrow(m) < 2) return(NULL)
    set.seed(2026); ct <- suppressWarnings(chisq.test(m, simulate.p.value = TRUE, B = 5000))
    list(chi = unname(ct$statistic), p = ct$p.value, V = sqrt(unname(ct$statistic) / (sum(m) * (min(dim(m)) - 1))))
  })

  output$k_leitura <- renderUI({
    d <- k_base(); r <- k_teste(); eu <- mean(d$continente == "Europa")
    corpo("Na seleção há ", b(nrow(d)), " medalhas",
          if ("Europa" %in% input$k_cont) paste0(", das quais ", b(pct(eu)), " são de países europeus") else "", ". ",
          if (is.null(r)) "Selecione ao menos dois continentes (e dois grupos de esportes com medalhas) para testar a associação."
          else paste0("O teste de independência dá p ", ifelse(r$p < 0.001, "< 0,001", paste("=", fp(r$p))), " e V de Cramér = ", b(num(r$V, 2)), ": ",
                      if (r$p < 0.05) "<span class='etiqueta-sim'>há associação</span> entre grupo de esportes e continente, de força "
                      else "<span class='etiqueta-nao'>sem evidência de associação</span>, com força ",
                      b(if (r$V < 0.1) "fraca" else if (r$V < 0.3) "moderada" else "forte"), "."))
  })

  output$k_boxes <- renderUI({
    r <- k_teste(); validate(need(!is.null(r), "O teste exige ao menos dois continentes e dois grupos de esportes."))
    layout_columns(fill = FALSE,
      caixa("Qui-quadrado", num(r$chi, 2), "table-cells"),
      caixa("p-valor (simulado)", fp(r$p), "flask"),
      caixa("V de Cramér", num(r$V, 2), "link", "0 = nenhuma associação"),
      caixa("Medalhas na seleção", sum(k_mat()), "medal"))
  })

  output$k_plot <- renderPlotly({
    d <- k_base() %>% count(continente, grupo) %>% group_by(continente) %>% mutate(prop = n / sum(n)) %>% ungroup() %>%
      mutate(valor = if (input$k_base == "n") n else prop,
             text = paste0(continente, " | ", grupo, "\n", n, " medalhas (", pct(prop, 0), " do continente)"))
    p <- ggplot(d, aes(continente, valor, fill = grupo, text = text)) + geom_col() +
      scale_fill_manual(values = c(Neve = COR$azul, `Patinação` = COR$vermelho, `Trenós` = COR$ouro, `Equipe no gelo` = COR$cinza)) +
      scale_y_continuous(labels = if (input$k_base == "p") percent else label_number()) +
      labs(x = NULL, y = if (input$k_base == "n") "Número de medalhas" else "% das medalhas do continente") + tema_app()
    plotar(p)
  })

  output$k_tab <- renderDT({
    m <- k_mat(); df <- as.data.frame(m, check.names = FALSE); df$Total <- rowSums(m); tabela(cbind(Grupo = rownames(m), df))
  })

  # 10. Comparador
  observeEvent(input$x_a1, { updateSelectInput(session, "x_a", selected = "Noruega"); updateSelectInput(session, "x_b", selected = "Estados Unidos") })
  observeEvent(input$x_a2, { updateSelectInput(session, "x_a", selected = "Itália");  updateSelectInput(session, "x_b", selected = "Alemanha") })
  observeEvent(input$x_a3, { updateSelectInput(session, "x_a", selected = "Brasil");  updateSelectInput(session, "x_b", selected = "Austrália") })

  x_base <- reactive({
    validate(need(input$x_a != input$x_b, "Escolha dois países diferentes."))
    long_e %>% filter(pais %in% c(input$x_a, input$x_b))
  })
  x_cat <- reactive({
    x_base() %>% count(categoria = .data[[input$x_eixo]], pais) %>%
      complete(categoria, pais = c(input$x_a, input$x_b), fill = list(n = 0)) %>%
      pivot_wider(names_from = pais, values_from = n)
  })

  output$x_leitura <- renderUI({
    w <- x_cat(); a <- input$x_a; bb <- input$x_b; ta <- sum(w[[a]]); tb <- sum(w[[bb]])
    la <- w$categoria[w[[a]] > w[[bb]]]; lb <- w$categoria[w[[bb]] > w[[a]]]
    ea <- w$categoria[w[[a]] > 0 & w[[bb]] == 0]; eb <- w$categoria[w[[bb]] > 0 & w[[a]] == 0]
    corpo(b(a), " tem ", b(pl(ta, "medalha", "medalhas")), " e ", b(bb), " tem ", b(pl(tb, "medalha", "medalhas")), ". Pelo agrupamento escolhido, ", b(a), " lidera em ", b(pl(length(la), "categoria", "categorias")),
          if (length(la)) paste0(" (", curto(la), ")") else "", " e ", b(bb), " em ", b(pl(length(lb), "categoria", "categorias")),
          if (length(lb)) paste0(" (", curto(lb), ")") else "", ". ",
          if (length(ea)) paste0("Só ", a, " medalhou em: ", curto(ea), ". ") else "",
          if (length(eb)) paste0("Só ", bb, " medalhou em: ", curto(eb), ".") else "")
  })

  output$x_boxes <- renderUI({
    f <- function(p) { d <- of[of$pais == p, ]; paste0(d$ouro, "-", d$prata, "-", d$bronze) }
    validate(need(input$x_a != input$x_b, "Escolha dois países diferentes."))
    layout_columns(fill = FALSE,
      caixa(paste(input$x_a, "(ouro-prata-bronze)"), f(input$x_a), "flag", paste(of$total[of$pais == input$x_a], "medalhas")),
      caixa(paste(input$x_b, "(ouro-prata-bronze)"), f(input$x_b), "flag", paste(of$total[of$pais == input$x_b], "medalhas")))
  })

  output$x_plot <- renderPlotly({
    d <- x_base() %>% count(categoria = .data[[input$x_eixo]], pais) %>%
      complete(categoria, pais = c(input$x_a, input$x_b), fill = list(n = 0)) %>%
      mutate(pais = factor(pais, levels = c(input$x_a, input$x_b)), text = paste0(pais, " | ", categoria, ": ", n, " medalhas"))
    ordem <- d %>% group_by(categoria) %>% summarise(t = sum(n)) %>% arrange(t) %>% pull(categoria)
    d$categoria <- factor(d$categoria, levels = ordem)
    p <- ggplot(d, aes(n, categoria, fill = pais, text = text)) + geom_col(position = position_dodge(width = .8), width = .75) +
      scale_fill_manual(values = setNames(c(COR$azul, COR$vermelho), c(input$x_a, input$x_b))) + labs(x = "Número de medalhas", y = NULL) + tema_app()
    plotar(p)
  })

  output$x_tab <- renderDT({
    x_base() %>% arrange(pais, id_evento) %>%
      transmute(País = pais, Disciplina = disciplina_pt, Evento = evento, Gênero = genero, Modalidade = modalidade, Medalha = medalha) %>%
      tabela(filter = "top")
  })
}

shinyApp(ui, server)

# textos.R - glossário e explicações de cada aba

GLOSSARIO <- list(
  "Quadro de medalhas oficial" = "Quadro do COI que ordena os países pelo número de ouros. Em caso de empate, olha as pratas e depois os bronzes. Os Atletas Individuais Neutros (AIN) não aparecem nele.",
  "Curva de Lorenz e índice de Gini" = "A curva de Lorenz mostra quanto das medalhas ficou com os países que ganharam menos. O Gini resume isso em um número: 0 quer dizer medalhas divididas igualmente e perto de 1 quer dizer quase tudo com poucos países.",
  "Índice de Herfindahl-Hirschman (HHI)" = "Soma das participações de cada país ao quadrado. Fica pequeno quando muitos países dividem as medalhas e cresce quando poucos dominam.",
  "Bootstrap" = "Repete o cálculo muitas vezes sorteando os 116 eventos com reposição. A variação entre as repetições dá o intervalo de confiança.",
  "Correlação de Spearman e Kendall" = "Medem o quanto duas ordenações concordam. 1 = mesma ordem, 0 = sem relação, -1 = ordem invertida.",
  "Teste binomial" = "Verifica se a proporção de ouros de um país é compatível com a proporção geral de ouros (cerca de 33%).",
  "Valor-p" = "Probabilidade de ver um resultado tão extremo quanto o observado se a hipótese nula fosse verdadeira. Usamos 0,05 como limite.",
  "Correção de Holm" = "Quando muitos países são testados ao mesmo tempo, alguns resultados podem dar significativos por acaso. A correção deixa o critério mais rigoroso.",
  "Distribuição de Poisson" = "Modelo para contagens em que a média e a variância são iguais. Se a variância é bem maior que a média, os dados são mais desiguais do que a Poisson prevê.",
  "Entropia normalizada" = "Mede o quanto as medalhas de um país estão espalhadas entre as 16 disciplinas: 0 = todas em uma só, 1 = divididas igualmente.",
  "Qui-quadrado e V de Cramér" = "O qui-quadrado testa se duas variáveis (aqui, grupo de esportes e continente) estão associadas. O V de Cramér mede a força da associação, de 0 a 1."
)

txt_inicio <- entenda(
  responde = "Quem lidera os Jogos e como isso muda conforme o critério escolhido.",
  como = "Cada barra é um país. Você escolhe quantos países ver, quais continentes e como ordenar (por ouros, pelo total ou pela pontuação 3-2-1).",
  interpretar = "Barras maiores = mais medalhas. Ao trocar o critério, a ordem dos países muda.")

txt_conc <- entenda(
  responde = "Se as medalhas estão espalhadas entre muitos países ou concentradas em poucos.",
  como = "Ordenamos os países do que tem menos medalhas para o que tem mais e vamos somando. Se todos tivessem o mesmo número, a curva ficaria na diagonal. O Gini mede o quanto ela se afasta, e o bootstrap dá o intervalo de confiança.",
  interpretar = "Usamos: Gini abaixo de 0,3 = concentração baixa, entre 0,3 e 0,5 = moderada, acima de 0,5 = alta. Só entram países com pelo menos uma medalha do tipo escolhido.",
  tecnico = "Intervalo de 95% por bootstrap percentílico, reamostrando os 116 eventos.")

txt_rank <- entenda(
  responde = "Se a posição de um país depende da regra usada para montar o ranking.",
  como = "Calculamos a posição de cada país em três critérios e comparamos dois deles. Cada ponto é um país: o eixo x é a posição no critério A e o eixo y no critério B.",
  interpretar = "Pontos na diagonal têm a mesma posição nos dois critérios. Acima da diagonal, o país fica melhor no critério B. A correlação mostra o quanto os rankings concordam.",
  tecnico = "Empates recebem a menor posição (ties.method = 'min').")

txt_bino <- entenda(
  responde = "Se algum país ganha proporcionalmente mais (ou menos) ouros do que os outros.",
  como = "Usamos a proporção geral de ouros (33%) como referência e fazemos o teste binomial exato para cada país. Como são vários testes, aplicamos uma correção.",
  interpretar = "Pontos vermelhos são países com proporção diferente da referência. Países com poucas medalhas têm intervalos muito largos, então é difícil mostrar diferença.",
  tecnico = "binom.test() bilateral, intervalo de Clopper-Pearson e p-valores corrigidos com p.adjust().")

txt_pois <- entenda(
  responde = "Se o total de medalhas por país segue uma distribuição de Poisson.",
  como = "Na Poisson a média e a variância são iguais. Comparamos as barras observadas com o que o modelo espera e testamos se a variância é compatível com a média.",
  interpretar = "Se as barras ficam longe dos pontos vermelhos e o índice de dispersão é bem maior que 1, poucos países concentram muitas medalhas e o modelo não serve.",
  tecnico = "Teste de dispersão D = (n-1)s²/média, comparado com qui-quadrado com n-1 graus de liberdade. Os esperados usam a Poisson truncada no zero.")

txt_espec <- entenda(
  responde = "Se cada país ganha medalhas em poucas disciplinas ou em muitas.",
  como = "Contamos as medalhas de cada país em cada disciplina e mostramos num mapa de calor (mais escuro = mais medalhas).",
  interpretar = "Uma linha com uma célula escura só é um país especialista. Entropia perto de 0 = especialista; perto de 1 = diversificado.")

txt_disc <- entenda(
  responde = "Em quais disciplinas poucos países dominam e em quais a disputa é mais aberta.",
  como = "Para cada disciplina contamos as medalhas por país. O HHI da disciplina mede a concentração.",
  interpretar = "Barras quase de uma cor só indicam disciplinas com um país dominante. Muitas cores e muito 'Outros' indicam disputa aberta.")

txt_gen <- entenda(
  responde = "Como as medalhas se dividem entre eventos masculinos, femininos e mistos, e entre provas individuais e de equipe.",
  como = "Classificamos cada medalha pelo gênero do evento e pela modalidade. O gráfico da direita mostra a porcentagem de medalhas em eventos femininos de cada país.",
  interpretar = "Eventos mistos não entram na porcentagem feminina. Intervalos largos indicam poucas medalhas.",
  tecnico = "Intervalos de 95% com prop.test() sem correção de continuidade.")

txt_cont <- entenda(
  responde = "Se o tipo de esporte em que o país ganha medalhas tem relação com o continente.",
  como = "Cruzamos grupo de esportes com continente e fazemos o teste qui-quadrado. Como algumas células têm poucas medalhas, o p-valor é calculado por simulação.",
  interpretar = "p-valor pequeno indica associação. O V de Cramér mostra a força: abaixo de 0,1 fraca, entre 0,1 e 0,3 moderada, acima de 0,3 forte.",
  tecnico = "chisq.test() com simulate.p.value = TRUE (5000 simulações).")

txt_comp <- entenda(
  responde = "Como dois países se comparam.",
  como = "Escolha dois países e como agrupar as medalhas (disciplina, grupo de esportes, gênero ou individual/equipe).",
  interpretar = "Categorias em que só um país tem barra são pontos fortes só dele. A tabela lista todas as medalhas.")

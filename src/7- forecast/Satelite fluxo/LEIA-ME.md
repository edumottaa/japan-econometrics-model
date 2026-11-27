# BVAR com satélite de fluxo via choque fiscal

O satélite estima a variação mensal do spread JGB 30Y–5Y com a variação do OIS 2Y desde
abril de 2024 e as compras líquidas estrangeiras defasadas em dois meses. No forecast,
o OIS segue a curva a termo da Bloomberg e o fluxo segue a média pós-YCC até a origem.

O forecast aproxima o spread do satélite em cada sorteio do BVAR de peso 0,980 usando o
choque fiscal/de prazo (7). A penalização, de 0,25 p.p. do spread por desvio-padrão de
choque, permite diferenças entre o alvo e a projeção. A âncora de 1,50% em dezembro de
2026 usa uma combinação de inovações. O juro terminal fica livre.

Execute `src/7- forecast/bvar estrutural/jgb30y_5y com tendencia/0- rodar forecast.R` para
gerar a previsão-base e os cenários antes de chamar o satélite. As saídas ficam em
`src/Outputs/Satelite fluxo fiscal/`. A curva JGB lê `resumo_forecast.csv`.
`forecast/premissas.csv` e `forecast/diagnosticos choques.csv` registram o alvo, a
projeção e os diagnósticos do condicionamento.

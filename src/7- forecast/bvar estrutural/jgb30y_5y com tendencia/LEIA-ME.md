# Forecast principal com spread via choque fiscal

Execute `0- rodar forecast.R` para reutilizar os 2.500 sorteios do BVAR de peso 0,980,
com tendência e spread JGB 30Y–5Y. O horizonte vai de setembro de 2026 a setembro de
2028 nos quatro cenários.

O executor gera os caminhos de Brent via choque de oferta e a previsão-base. O
satélite aproxima a trajetória do spread via choques fiscais e usa uma âncora de
1,50% para o juro curto em dezembro de 2026, com juro terminal livre.

A etapa intermediária gera `previsao_base_0980.rds` na pasta de produção. As projeções
finais e os diagnósticos ficam em `src/Outputs/Satelite fluxo fiscal/`. Para os
detalhes do condicionamento, consulte o LEIA-ME do satélite.

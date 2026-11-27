# Japan Econometrics Model

Projeto de análise e projeção da economia japonesa em R, com BVAR estrutural e regressões com erros ARIMA.

## Organização

| Pasta ou arquivo | Conteúdo | Git |
| --- | --- | --- |
| `src/1- data_collection/` | Coleta das séries | Versionar |
| `src/2- data_cleaning/` | Limpeza e organização dos dados | Versionar |
| `src/3- feature_engineering/` | Transformações das variáveis | Versionar |
| `src/4- plot data/` | Scripts dos gráficos descritivos | Versionar |
| `src/5- models/` | Estimação dos modelos | Versionar |
| `src/6- evaluation/` | Validação e diagnósticos | Versionar |
| `src/7- forecast/` | Cenários, projeções e gráficos | Versionar |
| `docs/` | Documentação e relatórios selecionados | Revisar e versionar |
| `code_run.R` | Execução do modelo principal | Versionar |
| `data/` | Dados brutos, processados e caches | Local; ignorado |
| `articles/` | Material de referência | Local; ignorado |
| `src/Outputs/` | Gráficos, tabelas e modelos gerados | Local; ignorado |
| `tmp/` | Arquivos de trabalho, renderizações e dependências | Local; ignorado |

As versões antigas e os experimentos permanecem nas pastas existentes. Os modelos de PIB, S2 e BVAR reduzido continuam em `src`. A organização para o Git não altera os caminhos usados pelos scripts.

## Modelo principal

BVAR estrutural com oito variáveis, inclinação JGB30Y–5Y, seis defasagens, tendência e ponderação exponencial de 0,980. Os cenários de Brent usam choques de oferta. O spread se aproxima da trajetória do satélite por choques fiscais. A entrada de execução é `src/code_run.R`.

## Forecast principal com âncora terminal do juro

O forecast em `src/7- forecast/bvar estrutural/jgb30y_5y com tendencia/` termina em setembro de 2028. O juro curto tem âncora de 1,50% em dezembro de 2026, obtida por uma combinação de inovações, e fica livre no fim da projeção.

Para executar cenários, forecast e gráficos com os 2.500 sorteios já estimados, use `src/7- forecast/bvar estrutural/jgb30y_5y com tendencia/0- rodar forecast.R`. O executor reutiliza o BVAR de peso 0,980 em `data/processed/bvar_producao_tendencia_jgb30_5_rho_0980`. Os resultados da projeção principal vão para `src/Outputs/Satelite fluxo fiscal/`.

Os scripts dos testes de rho 0,990, 0,980 e 0,970 foram removidos. Os resultados e modelos estimados desses testes permanecem nas pastas locais de dados e outputs.

O S2 explicativo trimestral está em `src/5- models/s2 models/s2 explicativo trimestral.R`. Os gráficos e diagnósticos são salvos em `src/Outputs/S2/explicativo trimestral/`. Essa primeira especificação ainda tem limitações nos diagnósticos e não identifica efeitos causais.

## Credenciais

As chaves de FRED e e-Stat ficam no arquivo local `.Renviron`, que não entra no Git. O formato está em `.Renviron.example`. Os scripts de coleta leem esse arquivo sem expor os valores.

## Antes do commit

1. Confira as alterações de código e os documentos que deseja manter.
2. Confira também as exclusões: arquivos gerados podem aparecer como removidos do Git, embora continuem na pasta local.
3. Se quiser guardar um gráfico ou uma tabela no repositório, copie somente a versão selecionada para uma subpasta de `docs/`.
4. Faça o commit pela interface ou pelo terminal quando terminar a revisão.

O `.gitignore` evita incluir novos dados, caches e temporários; arquivos já versionados precisam ser retirados do índice do Git uma vez para essa regra passar a valer. Isso não apaga os arquivos do computador. A remoção do índice também não elimina cópias que já estejam no histórico de commits.

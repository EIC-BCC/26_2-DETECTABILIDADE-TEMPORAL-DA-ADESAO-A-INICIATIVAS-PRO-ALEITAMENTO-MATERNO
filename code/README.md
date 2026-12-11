------------------------------------------------------------------------

# Pipeline de Código

Esta pasta centraliza o fluxo atual do projeto para detecção de eventos com Harbinger e também preserva o histórico de códigos antigos em `legacy/`.

## Ordem do processo

0.  `00-run-pipeline.R` Orquestra o pipeline completo.

1.  `01-config.R` Define caminhos, carrega pacotes e carrega a versão mais atual do Harbinger a partir de `C:/Git/dal/harbinger`.

2.  `02-UnifyMortalityData.R` Encontra e carrega automaticamente a base analítica mais recente disponível em `../data`.

3.  `03-prepare-analysis-base.R` Padroniza colunas, cria datas, identifica eventos de credenciamento e prepara a base para análise.

4.  `04-build-series-by-hospital.R` Constrói séries temporais por `CODE_CNES` com marcação de eventos e opção de suavização.

5.  `05-run-harbinger-change-points.R` Executa detectores de ponto de mudança do Harbinger sobre as séries dos hospitais.

6.  `06-evaluate-and-summarize.R` Avalia com tolerância temporal suave e resume resultados por campanha.

7.1. `07.1-plot-case-studies.R` Gera gráficos de hospitais e séries de interesse.

7.2. `07.2-plot-evaluate.R` Gera gráficos para avaliar e comparar o desempenho dos detectores de pontos de mudança.

7.5. `07.5-porte.R` Gera tabelas para analisar segundo o porte hospitalar.

7.6. `07.6-regiao.R` Gera tabelas para analisar por região geográfica.

7.7. `07.7-mapa.R` Gera mapas da distribuição geográfica dos hospitais.

Não utilizados:

8.  `08-evaluate-conditions` Gera gráficos para avaliar os detectores segundo o porte hospitalar ou por região geográfica
9.  `09-permutation-test` Teste de significância estatística dos resultados

## Saídas

As saídas intermediárias são gravadas em `output/`

## Histórico

Os códigos antigos foram movidos para `legacy/` apenas para preservação e consulta. O desenvolvimento novo deve acontecer nos scripts numerados da raiz desta pasta.

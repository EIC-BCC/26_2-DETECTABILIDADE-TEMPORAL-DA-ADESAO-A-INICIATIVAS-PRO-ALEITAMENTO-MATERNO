# Pipeline de Código

Esta pasta centraliza o fluxo atual do projeto para detecção de eventos com Harbinger e também preserva o histórico de códigos antigos em `legacy/`.

## Ordem do processo

1. `01-config.R`
   Define caminhos, carrega pacotes e carrega a versão mais atual do Harbinger a partir de `C:/Git/dal/harbinger`.
2. `02-load-latest-data.R`
   Encontra e carrega automaticamente a base analítica mais recente disponível em `../data`.
3. `03-prepare-analysis-base.R`
   Padroniza colunas, cria datas, identifica eventos de credenciamento e prepara a base para análise.
4. `04-build-series-by-hospital.R`
   Constrói séries temporais por `CODE_CNES` com marcação de eventos e opção de suavização.
5. `05-run-harbinger-change-points.R`
   Executa detectores de ponto de mudança do Harbinger sobre as séries dos hospitais.
6. `06-evaluate-and-summarize.R`
   Avalia com tolerância temporal suave e resume resultados por campanha.
7. `07-plot-case-studies.R`
   Gera gráficos de hospitais e séries de interesse.
8. `08-run-pipeline.R`
   Orquestra o pipeline completo.

## Saídas

As saídas intermediárias são gravadas em `output/`:

- `latest_data.rds`
- `analysis_base.rds`
- `hospital_series.rds`
- `detections.rds`
- `evaluation_summary.rds`
- `campaign_summary.csv`
- `plots/`

## Histórico

Os códigos antigos foram movidos para `legacy/` apenas para preservação e consulta. O desenvolvimento novo deve acontecer nos scripts numerados da raiz desta pasta.

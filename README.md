# TCC Ichiro

Repositório de apoio ao TCC sobre aleitamento materno, mortalidade neonatal e análise temporal de eventos.

Os arquivos LaTeX do texto principal foram levados para o Overleaf. Este repositório agora serve principalmente para:

- preservar dados, código e referências do projeto
- registrar o que ainda falta fazer no TCC
- manter histórico local de apoio à escrita e à análise

## Estrutura atual

### `code/`

Scripts e artefatos de análise em R.

- preparar base analítica
- construir séries temporais
- rodar detectores de eventos e pontos de mudança
- gerar tabelas, gráficos e estudos de caso

A pasta possui um README próprio.

### `data/`

Bases de dados e arquivos auxiliares usados na análise.

## Como executar

Para executar o pipeline completo de análise, utilize o script code/00-run-pipeline.R:

```         
code/00-run-pipeline.R
```

O script executa as etapas do processamento e da análise dos dados.

## Resultados

Os resultados gerados pelo pipeline ficam organizados em code/output/:

- `code/output/`: dados processados, objetos intermediários e tabelas;
- `code/output/plot/`: séries produzidas;
- `code/output/figures/`: figuras, gráficos e mapas gerados.

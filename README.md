# TCC Ichiro

------------------------------------------------------------------------

**Aluno:** Carlos Ichiro Falcão de Souza Matsushita

**Título do TCC:** DETECTABILIDADE TEMPORAL DA ADESÃO A INICIATIVAS PRÓ-ALEITAMENTO MATERNO POR MEIO DE PONTOS DE MUDANÇA

**Semestre de Defesa:** 2026/2

[PDF do TCC](https://github.com/EIC-BCC/26_2-DETECTABILIDADE-TEMPORAL-DA-ADESAO-A-INICIATIVAS-PRO-ALEITAMENTO-MATERNO/blob/main/TCC_Ichiro.pdf)

------------------------------------------------------------------------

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

------------------------------------------------------------------------

## Como executar

Para executar o pipeline completo de análise, utilize o script code/00-run-pipeline.R:

```         
code/00-run-pipeline.R
```

O script executa as etapas do processamento e da análise dos dados.

------------------------------------------------------------------------

## Resultados

Os resultados gerados pelo pipeline ficam organizados em code/output/:

- `code/output/`: dados processados, objetos intermediários e tabelas;
- `code/output/plot/`: séries produzidas;
- `code/output/figures/`: figuras, gráficos e mapas gerados.

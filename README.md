# paper-dev

Repositório de trabalho para o artigo sobre detectabilidade temporal da adesão a iniciativas pró-aleitamento materno por meio de detecção de pontos de mudança, com escopo nacional.

## Objetivo atual

O foco do projeto é responder, em escala Brasil, se a adesão a iniciativas como IHAC, BLH e Método Canguru deixa sinais detectáveis nas séries temporais hospitalares e se esses sinais tendem a ocorrer antes, no momento ou depois da data de credenciamento.

## Estrutura das pastas

### `code/`

Pasta principal de código. Todo o desenvolvimento novo deve acontecer aqui.

- `01-config.R`
  Carrega pacotes, define caminhos e carrega a versão mais atual do Harbinger a partir de `C:/Git/dal/harbinger`.
- `02-load-latest-data.R`
  Localiza e carrega automaticamente a base analítica mais recente disponível em `data/`.
- `03-prepare-analysis-base.R`
  Padroniza a base, cria datas, marca eventos de credenciamento e prepara os dados para análise.
- `04-build-series-by-hospital.R`
  Constrói séries por `CODE_CNES` e gera a versão suavizada para detecção.
- `05-run-harbinger-change-points.R`
  Executa detectores de ponto de mudança do Harbinger.
- `06-evaluate-and-summarize.R`
  Avalia as detecções com tolerância temporal suave e consolida resumos por campanha.
- `07-plot-case-studies.R`
  Gera gráficos de hospitais e casos de interesse.
- `08-run-pipeline.R`
  Orquestra o pipeline completo.
- `legacy/`
  Histórico de códigos antigos preservado apenas para consulta. Não deve ser usado como base para novas alterações.
- `README.md`
  Documentação específica da pipeline de código.

### `data/`

Pasta das bases e artefatos de dados.

- Deve conter a base analítica oficial do projeto.
- Hoje existem arquivos históricos em `.csv`, `.RData`, `.pdf` e `.html`.
- O fluxo novo tenta carregar automaticamente a base mais recente com perfil analítico.

### `Temas-Aleitamento/`

Pasta do artigo em LaTeX.

- `main.tex`
  Texto principal do artigo.
- `apendice.tex`
  Material preservado de versões anteriores que não deve entrar no corpo principal.
- `main.pdf`
  Compilação atual do artigo.
- `references.bib`
  Bibliografia usada no texto.
- `figures/` e `texto/`
  Figuras e material gráfico já existente.

### `references/`

Materiais de apoio bibliográfico e documentos externos usados como referência do projeto.

### `TemaTemplate/`

Template LaTeX de apoio. Não é o documento ativo do artigo.

## Fluxo recomendado

1. Atualizar ou validar a base oficial em `data/`.
2. Executar a pipeline em `code/` na ordem numérica ou chamar `08-run-pipeline.R`.
3. Verificar as saídas geradas em `code/output/` quando o pipeline estiver operacional.
4. Usar os resultados para alimentar tabelas, gráficos e estudos de caso no artigo em `Temas-Aleitamento/`.

## Atividades pendentes

### Dados

- Definir explicitamente qual arquivo em `data/` será tratado como base nacional oficial.
- Validar se a base escolhida cobre o Brasil inteiro e não apenas um recorte estadual.
- Revisar consistência de datas de credenciamento, colunas de mortalidade e granularidade temporal.

### Código

- Testar a pipeline ponta a ponta em um ambiente com `Rscript` disponível no `PATH`.
- Confirmar se o carregamento automático da base está escolhendo o arquivo correto.
- Ajustar detectores e parâmetros do Harbinger para o cenário nacional.
- Produzir saídas reprodutíveis em `code/output/`.

### Artigo

- Fortalecer a seção de trabalhos relacionados.
- Defender o ineditismo em comparação com TCC e relatórios anteriores do grupo.
- Inserir estudos de caso visuais com hospitais selecionados.
- Refinar a metodologia, especialmente a definição formal da tolerância temporal suave.

## Regras práticas

- Desenvolvimento novo de código: apenas em `code/`.
- Documento ativo do artigo: apenas em `Temas-Aleitamento/`.
- Códigos antigos: consultar em `code/legacy/`, sem reutilização direta sem refatoração.
- Artefatos gerados temporariamente não devem ser mantidos fora das pastas do fluxo principal.

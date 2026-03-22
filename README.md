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

### `data/`

Bases de dados e arquivos auxiliares usados na análise.

### `references/`

Materiais de apoio bibliográfico e documentos externos.

### `TCC-Ichiro/`

Pasta reservada para materiais locais do TCC. No momento, o texto principal está sendo mantido no Overleaf.

## O que ainda precisa ser feito no TCC

### Prioridade alta

- preencher os metadados finais no Overleaf: nome completo do aluno, orientador, coorientador e banca
- revisar capa, folha de rosto, resumo e abstract
- conferir se todas as figuras, tabelas e referências citadas aparecem corretamente no PDF final
- fechar a versão final da introdução, metodologia, resultados e conclusão sem trechos provisórios

### Texto e conteúdo

- fortalecer a justificativa e a motivação do problema
- deixar explícita a pergunta de pesquisa e a hipótese principal
- revisar a seção de trabalhos relacionados para destacar o diferencial do TCC
- refinar a metodologia para explicar claramente:
  - origem da base
  - unidade de análise
  - definição dos eventos
  - critério de detecção
  - interpretação temporal dos resultados
- revisar a conclusão para separar:
  - principais achados
  - limitações
  - trabalhos futuros

### Resultados

- validar quais gráficos e tabelas entram na versão final
- selecionar estudos de caso mais fortes e visualmente claros
- conferir se os resultados descritos no texto batem com os números e figuras finais
- decidir se resultados legados entram no corpo principal ou apenas como material suplementar

### Bibliografia

- revisar consistência das referências no Overleaf
- conferir nomes de autores, anos, títulos e periódicos
- remover referências não citadas, se a versão final exigir
- verificar se o estilo bibliográfico adotado no Overleaf é o desejado

### Formatação

- revisar numeração de capítulos, figuras, tabelas e apêndices
- conferir sumário, lista de figuras e lista de tabelas
- corrigir warnings de layout que afetem a apresentação final
- validar se o template do CEFET ou da instituição está sendo seguido corretamente

## Fluxo de trabalho recomendado

1. Manter o texto principal no Overleaf.
2. Usar este repositório para atualizar dados, código e referências.
3. Quando houver mudança relevante em figuras, tabelas ou bibliografia, refletir isso no Overleaf.
4. Antes da entrega final, fazer uma revisão cruzada entre:
   - texto do Overleaf
   - resultados gerados pelo código
   - referências efetivamente usadas

## Observações

- O foco do repositório não é mais compilar localmente o TCC principal.
- Se os fontes do Overleaf voltarem a ser versionados aqui, este `README` deve ser atualizado novamente.

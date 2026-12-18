---
title: "Relatório de Atividades — {{AUTHOR}}"
subtitle: "{{ORG}} — {{START_BR}} a {{END_BR}}"
date: "Gerado em {{TODAY_BR}}"
lang: pt-BR
papersize: a4
fontsize: 10pt
margin:
  x: 2cm
  y: 1.8cm
header-includes: |
  ```{=typst}
  #show figure: set block(breakable: true)
  #show table: set text(size: 9pt)
  #set table(inset: (x: 4pt, y: 2.5pt))
  #show table.cell: set par(justify: false)
  #show link: set text(fill: rgb("#1a4f9c"))
  ```
---

<!-- Impersonal, third person. Every claim cites a linked PR, issue or page.
     Fill from data/*.json and the MCP results; delete these comments. -->

# 1. Contexto

<!-- What the product is; which installations/clients appear in the period and
     why; where code, tasks and documentation live; how changes flow
     (pull request with reviewers, automated pipeline). -->

Neste relatório, **entregas** são alterações de autoria de {{AUTHOR}}; **revisões** são alterações de colegas que ele avaliou, com aprovação ou pedido de alterações registrado no Bitbucket.

# 2. Resumo do período

{{AUTHOR}} concentrou-se em {{N}} frentes:

1. **{{Frente 1}}.** <!-- one or two sentences with linked refs -->
2. **{{Frente 2}}.**
3. **{{Frente 3}}.**
4. **{{Frente 4}}.**

| Indicador                                             | Valor | Evidência                           |
| :---------------------------------------------------- | ----: | :---------------------------------- |
| PRs de autoria mescladas na versão principal (main)   |       | Bitbucket e git; seção 5            |
| PRs de autoria mescladas em outras branches           |       |                                     |
| PRs de autoria em aberto em {{END_BR}}                |       |                                     |
| PRs de colegas mescladas com aprovação de {{AUTHOR}}  |       | participantes no Bitbucket; seção 5 |
| PRs de colegas com pedido de alterações               |       |                                     |
| PRs com {{AUTHOR}} como revisor (30 dias)             |       | Atlassian (atividade de revisão)    |
| Tarefas Jira com atividade ({{n}} abertas no período) |       | Atlassian                           |
| Páginas Confluence: criadas / revisadas               |       |                                     |
| Commits de autoria publicados no Bitbucket            |       | git, branches remotas; {{d}} dias   |
| Registros de commit na Atlassian                      |       | Atlassian; {{d}} dias               |

# 3. Linha do tempo

<!-- One paragraph per week: "**DD a DD/mês.** *Entregas:* ... *Revisões:* ..." -->

# 4. Detalhe por frente

## 4.1 {{Frente 1}}

**Objetivo registrado.** <!-- quoted from issue title or PR description, cited -->

**Entregas.**

**Revisões.**

**Estado e pendências.**

## 4.2 {{Frente 2}}

## 4.3 {{Frente 3}}

## 4.4 {{Frente 4}}

# 5. Pull requests do período

| Data | PR  | Título | Papel |
| :--- | :-- | :----- | :---- |

<!-- rows: | 18/12 | [#172] | Proteção opcional de memória do servidor de mapas | Entrega | -->

# 6. Fontes e limites

- **Jira, Confluence e Bitbucket:** atividade dos últimos 30 dias associada ao usuário {{AUTHOR}}, via integração somente leitura. <!-- list blocked endpoints -->
- **Cópia local do repositório:** autoria de cada pull request apurada pelos commits; "revisão" exige aprovação ou pedido de alterações registrado.
- **Sessões OpenCode e ChatGPT:** apenas as de tema do projeto, usadas para confirmar datas e contexto; não entram nos números.
- <!-- excluded sources, one line each -->
- Sem senhas, endereços internos ou dados pessoais de clientes. Os links levam aos sistemas da organização, que exigem acesso.

<!-- Reference links; keep sorted. -->

[PROJ-000]: https://example.atlassian.net/browse/PROJ-000
[#000]: https://bitbucket.org/example-workspace/example-repo/pull-requests/000

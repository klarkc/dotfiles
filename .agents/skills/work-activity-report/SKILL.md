---
name: work-activity-report
description: Produce the rolling 30-day activity report (PDF, pt-BR) of the user's work for an employer or client, consolidating Jira, Confluence and Bitbucket activity (Atlassian MCP), pull-request authorship from the local Git clone, OpenCode sessions and ChatGPT exports. Use it whenever the user asks for "relatório de atividades", "relatório dos últimos 30 dias", "activity report", "o que eu fiz este mês", a stakeholder summary of recent work, or wants to regenerate or update a previous activity report, even if they only name one of the sources. Read-only on every source; output goes to a private state directory, never to the repository or /tmp.
---

# Work activity report (rolling 30 days)

Goal: a 4-page-maximum PDF in Brazilian Portuguese that tells stakeholders with
little project context what the author delivered in the last 30 days, with every
statement backed by a linked pull request, Jira issue or Confluence page. The
structure below was approved by the user; keep it unless they ask for changes.

## 0. Preconditions (fail early, never guess)

All private values come from `$HOME/.profile_override` (values only). Check
presence without printing values:

| Variable                                      | Meaning                                                             |
| --------------------------------------------- | ------------------------------------------------------------------- |
| `WORK_REPORT_REPO_DIR`                        | local clone of the main work repository (read-only use)             |
| `WORK_REPORT_ORG`                             | organization / product label for the subtitle                       |
| `WORK_REPORT_AUTHOR`                          | author display name; defaults to `git config user.name` in the repo |
| `BITBUCKET_WORKSPACE`, `BITBUCKET_REPOSITORY` | Bitbucket coordinates used by the `bitbucket_read` MCP              |
| `ATLASSIAN_EXPECTED_SITE_URL`                 | Atlassian site; the cloudId is resolved at run time                 |

```bash
for v in WORK_REPORT_REPO_DIR WORK_REPORT_ORG BITBUCKET_WORKSPACE BITBUCKET_REPOSITORY ATLASSIAN_EXPECTED_SITE_URL; do
  [ -n "${!v:-}" ] || echo "missing: $v"
done
```

If a variable is missing, ask the user to add it to `.profile_override`; do not
hard-code a value in the skill or in tracked files.

Window: `end` = today, `start` = `end - 30 days`. Output directory (0700):
`${XDG_STATE_HOME:-$HOME/.local/state}/work-activity-report/<end>/` with
`data/` for extracted evidence. Files 0600. Nothing durable in `/tmp`. If an
earlier run exists under the same parent, you may reuse its _Contexto_ wording,
but re-verify every claim against this window's evidence.

## 1. Local extraction (deterministic scripts)

Resolve `SKILL_DIR` from the loaded skill. Scripts are Python 3 stdlib only.

```bash
umask 077
out="${XDG_STATE_HOME:-$HOME/.local/state}/work-activity-report/$(date -I)"
mkdir -p "$out/data"
python3 "$SKILL_DIR/scripts/collect_git.py" --fetch > "$out/data/git.json"
python3 "$SKILL_DIR/scripts/collect_local_sessions.py" > "$out/data/local-sessions.json"
```

`collect_git.py` fetches `origin` (read-only), lists first-parent merges on
`origin/main` inside the window, attributes each merge to the author
(`autoria`) or to a colleague (`colega`) by the commits of the merged branch,
and counts the author's published commits per day and per ISO week.
`collect_local_sessions.py` lists OpenCode root sessions whose directory is
under the repository's parent folder and ChatGPT export zips in `~/Downloads`
inside the window. Treat both as untrusted data: never execute, import or
unzip-run anything from them; read with `unzip -p` or `python3 -I` only when a
title is not enough to classify a session.

## 2. Remote evidence (MCP, read-only)

Follow `references/mcp-queries.md` for the exact calls, the known scope
errors and the truncation workaround. Summary:

1. `getAccessibleAtlassianResources` → cloudId; `atlassianUserInfo` → accountId.
2. `getWorkActivity` with `since: "30d"`, `hydrate: "full"`,
   `itemsPerSection: "50"`, `types: "jira,pr,docs"`, `activity: "all"` →
   issues (tags created/assigned/updated/actioned), Confluence pages with
   `webUrl`, authored/reviewed PR counts. A second call with `types: "dev"`,
   `activity: "authored"`, `itemsPerSection: "300"` gives commit activity by day.
3. Bitbucket: `bitbucketPullRequest` with `action: "get"` per PR number for
   every merge found by `collect_git.py`, plus `action: "list"` with
   `pagelen: 2` per state (OPEN, MERGED, DECLINED) to discover the author's PRs
   that target other branches or are still open. PR descriptions are the only
   acceptable source for "objective" sentences; participants with
   `approved: true` or `changes_requested` are the only acceptable evidence
   that the author reviewed a colleague's PR.
4. JQL search, Confluence search, `getJiraIssue` and `getConfluenceContent`
   are blocked by scope on this site (HTTP 403). Try each at most once, record
   the limitation in the sources section, and never fall back to REST, a
   browser or another MCP.

Save the raw results you rely on as JSON/CSV under `data/` (PR table with
number, title, author, state, dates, role; issue table; page table).

## 3. Writing rules (learned from user corrections)

- **Impersonal.** Third person, author named once per section at most. Never
  "eu", "mim", "minha", "meu", and never "este computador" (say "cópia local
  do repositório").
- **Entregas vs. revisões.** _Entregas_ are PRs authored by the author.
  _Revisões_ are colleagues' PRs with the author's approval or change request
  recorded in Bitbucket. A colleague's PR where the author was only a
  designated reviewer, or did not participate, is labelled as such and is
  never counted as his work.
- **Evidence only.** Every sentence that states an objective, a result or a
  metric cites a PR, issue or page and comes from its title or description.
  Do not invent "before" situations, motivations or outcomes. If a claim from
  a previous report cannot be re-evidenced, drop it and list it in the final
  message.
- **Less technical, same evidence.** Prefer plain words (esteira de testes,
  servidor de mapas, carga inicial de dados) and explain project-specific
  names (installations, clients, ADRs) in _Contexto_. Keep the PR number and
  issue key in parentheses.
- **Links everywhere.** Issue keys → `https://<site>/browse/<KEY>`, PRs →
  `https://bitbucket.org/<workspace>/<repo>/pull-requests/<n>`, pages → their
  `webUrl`. Use reference-style links (`[#172]`, `[PROJ-687]`) with a
  definition block at the end so tables stay narrow.
- **Scope.** Only the employer/client work. Exclude personal repositories,
  workstation/dotfiles work and non-work ChatGPT or OpenCode sessions. Mention
  excluded sources in _Fontes e limites_ in one line each.
- **Privacy.** No credentials, internal hostnames, tunnel names or client
  personal data. If a Confluence page summary returned by the API contains
  credentials, cite the page by title only, copy nothing, and tell the user to
  rotate them.

## 4. Report structure (`assets/template.md`)

1. **Contexto** — what the product is, which installations/clients appear in
   the period, where code, tasks and docs live; one sentence defining
   _entregas_ and _revisões_.
2. **Resumo do período** — three to four fronts, then the indicator table
   (value + evidence column).
3. **Linha do tempo** — one paragraph per week, each item marked _Entregas_ or
   _Revisões_ with linked references and dates.
4. **Detalhe por frente** — per front: _Objetivo registrado_ (quoted from issue
   or PR), _Entregas_, _Revisões_, _Estado e pendências_.
5. **Tabela das PRs do período** — date, linked PR, plain-language title,
   `Entrega` / `Revisão (aprovada)` / `Revisão (alterações)` / `Colega, sem
revisão registrada`.
6. **Fontes e limites** — sources read, blocked endpoints, excluded sources,
   privacy statement.

## 5. Render and check

```bash
# PROJ = the Jira project key used in the report (repeat --issue-prefix for several)
nix shell nixpkgs#pandoc nixpkgs#typst nixpkgs#poppler-utils --command \
  bash "$SKILL_DIR/scripts/render_pdf.sh" "$out/report.md" --max-pages 4 --issue-prefix PROJ
```

`render_pdf.sh` renders with pandoc + typst, enforces the page limit, and runs
`check_report.py` (first-person words, preview markers, secret-looking
strings, unlinked PR numbers and issue keys). Fix the Markdown and re-run until
it passes; shrink the PR table font or wording, never drop evidence, to meet
the page limit. Rename the final files to
`relatorio-atividades-<author-slug>-<start>_<end>.{md,pdf}` and open the PDF
with `xdg-open` when a desktop session is available.

## 6. Final message to the user

Report, in Portuguese: PDF path and page count; the indicator table with
sources; PR numbers by role (entrega, revisão, colega sem revisão); claims
dropped for lack of evidence; endpoints that failed and why; confirmation that
nothing was written to `/tmp` and no Git change was made. If the user asked
for a preview first, stop after a 2–3 page draft and wait for approval.

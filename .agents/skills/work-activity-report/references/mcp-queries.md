# MCP queries that work for the activity report

All calls are read-only and run inside Code Mode `execute`. Replace
`cloudId` with the value returned by `getAccessibleAtlassianResources`;
never store it in tracked files.

## Atlassian

```js
const { data } = await tools.atlassian.getAccessibleAtlassianResources({});
const cloudId = data.resources[0].cloudId; // check url matches ATLASSIAN_EXPECTED_SITE_URL
const me = await tools.atlassian.atlassianUserInfo({});

// Issues, pages and PR counts for the window
const work = await tools.atlassian.getWorkActivity({
	cloudId,
	since: "30d",
	hydrate: "full",
	itemsPerSection: "50",
	types: "jira,pr,docs",
	activity: "all",
});
// work.items.sections.issues[]  -> key, summary, status, webUrl, tags (created/assigned/updated/actioned), activityAt
// work.items.sections.pages[]   -> title, webUrl, tags (created/contributed/updated), activityAt
// work.counts.sections.pullRequests.matched / reviewedPullRequests.matched

// Commit activity by day (IDs only; use for day counts)
const dev = await tools.atlassian.getWorkActivity({
	cloudId,
	since: "30d",
	hydrate: "summary",
	itemsPerSection: "300",
	types: "dev",
	activity: "authored",
});
```

Known limits on this site (HTTP 403, scope `*:agent-interface` missing):
`searchJiraIssuesUsingJql`, `searchConfluence`, `getJiraIssue`,
`getConfluenceContent`. Try once, record in _Fontes e limites_, do not fall
back to REST, a browser or another MCP. PR items from `getWorkActivity` carry
only ARIs; take titles from Bitbucket.

If a page summary (for example an access or credentials page) contains
secrets, cite it by title only and tell the user to rotate them.

## Bitbucket (`bitbucket`)

Use only the read tools (`getPullRequest`, `listPullRequests`); this MCP also
exposes write tools, which this report must never call.

```js
const ws = process.env.BITBUCKET_WORKSPACE,
	repo = process.env.BITBUCKET_REPOSITORY; // or ask the user
// Details for one PR: title, description, author, state, participants (approved / state), dates
const pr = await tools.bitbucket.getPullRequest({
	workspaceId: ws,
	repoId: repo,
	prId: 172,
});

// Discovery lists truncate above ~2 items per page; page with pagelen 2 and stop when updated_on < start
const page = await tools.bitbucket.listPullRequests({
	workspaceId: ws,
	repoId: repo,
	state: "MERGED",
	pagelen: 2,
	page: 1,
});
```

Use `participants[]` (`approved: true`, `state: "changes_requested"`) as the
only evidence of a review by the author. Fetch PRs one at a time: batches of
more than ~10 concurrent `get` calls time out.

## Evidence files to keep under `data/`

- `prs.csv`: number, title, author, state, created, merged/closed, destination branch, role (entrega / revisão aprovada / revisão com alterações / colega sem revisão / colega sem participação).
- `jira.csv`: key, summary, status, tags, activity date, url.
- `pages.csv`: title, url, tags, activity date.
- `contagens.json`: every number that appears in the indicator table with its source.

// Offline unit checks: sanitizer, option validation and the exclusion rule.
// Run: node .local/lib/opencode-intervention-alerts/test_unit.mjs
import assert from "node:assert/strict";
import { createPlugin, parseOptions, sanitize } from "./index.js";

const secret = "synthetic" + "x".repeat(40);
for (const input of [
	`curl -H "Authorization: Bearer ${secret}" https://example.invalid`,
	`https://user:${secret}@example.invalid/a?token=${secret}`,
	`deploy --password ${secret}`,
	`API_KEY=${secret} make`,
]) {
	assert.ok(!sanitize(input).includes(secret), input);
}
assert.equal(sanitize("shell git status *"), "shell git status *");

assert.throws(() => parseOptions({}), /absolute http\(s\) webhook/);
assert.throws(() => parseOptions({ webhook: "file:///tmp/x" }), /http\(s\)/);
assert.throws(
	() => parseOptions({ webhook: "http://u:p@127.0.0.1/" }),
	/credentials/,
);
assert.throws(
	() => parseOptions({ webhook: "http://127.0.0.1/", timeoutMs: 60_000 }),
	/timeoutMs/,
);
assert.throws(
	() => parseOptions({ webhook: "http://127.0.0.1/", tokenEnv: "$(id)" }),
	/tokenEnv/,
);
assert.deepEqual(parseOptions({ webhook: "http://127.0.0.1:1/" }).skipClients, [
	"acp",
]);

// Drive the plugin with a fake host: one ACP-marked session, one assistant-titled
// session, one ordinary child session whose parent is not excluded.
async function deliveries(options, env) {
	const sent = [];
	const sessions = {
		ses_acp: {
			id: "ses_acp",
			title: "Editor",
			metadata: { "opencode.acp.additionalDirectories": [] },
			location: { directory: "/w" },
		},
		ses_assistant: {
			id: "ses_assistant",
			title: "ZeroClaw · triage",
			location: { directory: "/w" },
		},
		ses_root: {
			id: "ses_root",
			title: "Human work",
			location: { directory: "/w" },
		},
		ses_child: {
			id: "ses_child",
			parentID: "ses_root",
			title: "child",
			location: { directory: "/w" },
		},
	};
	const events = ["ses_acp", "ses_assistant", "ses_child", "ses_child"].map(
		(sessionID, index) => ({
			id: "evt_" + index,
			created: 0,
			type: "permission.asked",
			data: {
				id: index === 3 ? "per_2" : "per_" + index,
				sessionID,
				action: "shell",
				resources: ["ls"],
			},
		}),
	);
	const previous = process.env.OPENCODE_CLIENT;
	if (env === undefined) delete process.env.OPENCODE_CLIENT;
	else process.env.OPENCODE_CLIENT = env;
	globalThis.__opencodeInterventionAlerts.seen.clear();
	globalThis.__opencodeInterventionAlerts.logged.clear();
	try {
		const plugin = createPlugin(async (url, init) => {
			sent.push(JSON.parse(init.body));
			return new Response(null, { status: 204 });
		});
		await plugin.setup({
			options: { webhook: "http://127.0.0.1:9/", ...options },
			location: undefined,
			session: { get: async ({ sessionID }) => sessions[sessionID] },
			event: {
				subscribe: async function* () {
					yield* events;
				},
			},
		});
		await new Promise((resolve) => setTimeout(resolve, 50));
	} finally {
		if (previous === undefined) delete process.env.OPENCODE_CLIENT;
		else process.env.OPENCODE_CLIENT = previous;
	}
	return sent;
}

let sent = await deliveries({ skipTitlePrefixes: ["ZeroClaw ·"] });
assert.deepEqual(
	sent.map((alert) => alert.sessionID),
	["ses_child"],
	"ACP metadata, title prefix and dedupe",
);
assert.equal(
	sent[0].title,
	"Human work",
	"title comes from the top-level session",
);
sent = await deliveries({}, "acp");
assert.equal(sent.length, 0, "an ACP server process is skipped entirely");
sent = await deliveries({ skipMetadataKeys: [] });
assert.equal(sent.length, 3, "exclusion rule is configurable");
console.log("intervention-alerts unit: ok");

// zeroclaw-notify format: bounded text, stable idempotency key, no extra fields.
{
	const { notifyBody, parseOptions } = await import("./index.js");
	const n = notifyBody({
		kind: "permission",
		sessionID: "ses_x",
		title: "Fix build",
		directory: "/w",
		requestID: "per_1",
		summary: "bash make test",
		at: "2026-01-01T00:00:00.000Z",
	});
	assert.deepEqual(Object.keys(n).sort(), ["idempotencyKey", "text"]);
	assert.equal(
		n.text,
		'OpenCode session ses_x needs a permission: "Fix build" in /w\nbash make test',
	);
	assert.equal(n.idempotencyKey, "permission:per_1:2026-01-01T00:00:00.000Z");
	assert.ok(
		notifyBody({
			kind: "error",
			sessionID: null,
			summary: "x".repeat(5000),
			at: "t",
		}).text.length <= 2000,
	);
	assert.equal(
		parseOptions({
			webhook: "http://127.0.0.1:1/api/notify",
			format: "zeroclaw-notify",
		}).format,
		"zeroclaw-notify",
	);
	assert.throws(() =>
		parseOptions({ webhook: "http://127.0.0.1:1/", format: "xml" }),
	);
}

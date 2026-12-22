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
			options: { webhook: "http://127.0.0.1:9/", delaySeconds: 0, ...options },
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
assert.throws(
	() => parseOptions({ webhook: "http://127.0.0.1/", delaySeconds: -1 }),
	/delaySeconds/,
);
assert.equal(parseOptions({ webhook: "http://127.0.0.1/" }).delaySeconds, 60);

// Delay: a request answered or cancelled before the delay never alerts; one
// still pending when the timer fires does; errors skip the delay.
{
	const sent = [];
	const timers = new Map();
	let next = 0;
	const fake = {
		set: (fn, ms) => {
			assert.equal(ms, 30_000);
			timers.set(++next, fn);
			return next;
		},
		clear: (id) => timers.delete(id),
	};
	const session = {
		id: "ses_h",
		title: "Human",
		location: { directory: "/w" },
	};
	const ev = (type, data) => ({
		id: "e" + Math.random(),
		created: 0,
		type,
		data,
	});
	const events = [
		ev("permission.asked", {
			id: "per_done",
			sessionID: "ses_h",
			action: "shell",
			resources: ["a"],
		}),
		ev("permission.asked", {
			id: "per_open",
			sessionID: "ses_h",
			action: "shell",
			resources: ["b"],
		}),
		ev("form.created", {
			form: { id: "frm_gone", sessionID: "ses_h", fields: [{}] },
		}),
		ev("permission.replied", {
			sessionID: "ses_h",
			requestID: "per_done",
			reply: "once",
		}),
		ev("form.cancelled", { id: "frm_gone", sessionID: "ses_h" }),
		ev("session.execution.failed", {
			sessionID: "ses_h",
			error: { type: "api" },
		}),
	];
	globalThis.__opencodeInterventionAlerts.seen.clear();
	const plugin = createPlugin(async (url, init) => {
		sent.push(JSON.parse(init.body));
		return new Response(null, { status: 204 });
	}, fake);
	await plugin.setup({
		options: { webhook: "http://127.0.0.1:9/", delaySeconds: 30 },
		session: { get: async () => session },
		event: {
			subscribe: async function* () {
				yield* events;
			},
		},
	});
	await new Promise((resolve) => setTimeout(resolve, 50));
	assert.deepEqual(
		sent.map((a) => a.kind),
		["error"],
		"errors are immediate",
	);
	assert.equal(
		timers.size,
		1,
		"answered and cancelled requests drop their timer",
	);
	for (const fn of timers.values()) fn();
	await new Promise((resolve) => setTimeout(resolve, 50));
	assert.deepEqual(
		sent.map((a) => a.requestID),
		[null, "per_open"],
		"only the request still pending is alerted",
	);
}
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
		'🔐 OpenCode precisa de permissão\nSessão: "Fix build" (ses_x)\nPasta: /w\nPedido: bash make test',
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

// Rich zeroclaw-notify alerts: context, question text, buttons and the
// loopback callback that answers the request.
{
	const { contextOf, formActions, formQuestion, excerpt } =
		await import("./index.js");
	const secret = "synthetic" + "y".repeat(40);
	const ctxOf = contextOf([
		{ type: "user", text: `rode o deploy com TOKEN=${secret}` },
		{
			type: "assistant",
			content: [
				{ type: "reasoning", text: "hidden" },
				{ type: "text", text: "Vou parar o pipeline antigo." },
			],
		},
	]);
	assert.equal(ctxOf.reply, "Vou parar o pipeline antigo.");
	assert.ok(!ctxOf.request.includes(secret), "context is sanitized");
	assert.ok(
		!JSON.stringify(ctxOf).includes("hidden"),
		"reasoning is never sent",
	);
	assert.ok(
		excerpt("palavra ".repeat(100) + "fim", 50, true).startsWith("…") &&
			excerpt("palavra ".repeat(100) + "fim", 50, true).endsWith("fim"),
	);
	assert.deepEqual(
		formActions({
			fields: [
				{
					key: "k",
					type: "string",
					options: [
						{ value: "a", label: "A" },
						{ value: "b", label: "B" },
					],
				},
			],
		}).map((a) => [a.id, a.label, a.value]),
		[
			["opt.0", "A", "a"],
			["opt.1", "B", "b"],
		],
	);
	assert.deepEqual(
		formActions({ fields: [{ key: "k", type: "boolean" }] }).map(
			(a) => a.value,
		),
		[true, false],
	);
	assert.deepEqual(
		formActions({ fields: [{ key: "a", type: "string" }] }),
		[],
		"free text has no buttons",
	);
	assert.deepEqual(
		formActions({
			fields: [
				{ key: "a", type: "boolean" },
				{ key: "b", type: "boolean" },
			],
		}),
		[],
		"several fields have no buttons",
	);
	assert.equal(
		formQuestion({
			title: "Deploy",
			fields: [{ key: "k", title: "Qual ambiente?" }],
		}),
		"Deploy — Qual ambiente?",
	);
	assert.throws(
		() => parseOptions({ webhook: "http://127.0.0.1/", actions: true }),
		/requires format zeroclaw-notify/,
	);

	const sent = [];
	const replies = [];
	const session = {
		id: "ses_h",
		title: "Human",
		location: { directory: "/w" },
	};
	const ev = (type, data) => ({
		id: "e" + Math.random(),
		created: 0,
		type,
		data,
	});
	let release;
	const gate = new Promise((resolve) => (release = resolve));
	const events = [
		ev("permission.asked", {
			id: "per_1",
			sessionID: "ses_h",
			action: "bitbucket_stopPipeline",
			resources: ["*"],
		}),
		ev("form.created", {
			form: {
				id: "frm_1",
				sessionID: "ses_h",
				title: "Escolha",
				fields: [
					{
						key: "env",
						type: "string",
						title: "Ambiente?",
						options: [{ value: "prod", label: "Produção" }],
					},
				],
			},
		}),
		ev("form.created", {
			form: {
				id: "frm_free",
				sessionID: "ses_h",
				fields: [{ key: "t", type: "string" }],
			},
		}),
		ev("permission.asked", {
			id: "per_late",
			sessionID: "ses_h",
			action: "shell",
			resources: ["x"],
		}),
	];
	globalThis.__opencodeInterventionAlerts.seen.clear();
	const plugin = createPlugin(async (url, init) => {
		sent.push(JSON.parse(init.body));
		return new Response(null, { status: 204 });
	});
	await plugin.setup({
		options: {
			webhook: "http://127.0.0.1:9/api/notify",
			format: "zeroclaw-notify",
			delaySeconds: 0,
		},
		session: {
			get: async () => session,
			context: async () => [
				{ type: "user", text: "pare o pipeline" },
				{ type: "assistant", content: [{ type: "text", text: "Vou parar." }] },
			],
			form: { reply: async (input) => replies.push(["form", input]) },
		},
		permission: { reply: async (input) => replies.push(["permission", input]) },
		event: {
			subscribe: async function* () {
				yield* events;
				await gate;
				yield ev("permission.replied", {
					sessionID: "ses_h",
					requestID: "per_late",
					reply: "once",
				});
			},
		},
	});
	await new Promise((resolve) => setTimeout(resolve, 200));
	assert.equal(sent.length, 4);
	const byID = (id) => sent.find((a) => a.idempotencyKey.includes(`:${id}:`));
	const [perm, form, free, late] = [
		"per_1",
		"frm_1",
		"frm_free",
		"per_late",
	].map(byID);
	assert.match(
		perm.text,
		/^🔐 OpenCode precisa de permissão\nSessão: "Human" \(ses_h\)\nPasta: \/w\nPedido: bitbucket_stopPipeline \*\nÚltimo pedido: pare o pipeline\nContexto: Vou parar\.$/,
	);
	assert.deepEqual(
		perm.actions.map((a) => a.id),
		["once", "always", "reject"],
	);
	assert.match(
		perm.callback.url,
		/^http:\/\/127\.0\.0\.1:\d+\/opencode-intervention-alerts\/callback$/,
	);
	assert.ok(perm.callback.token.length >= 32);
	assert.match(form.text, /Pergunta: Escolha — Ambiente\?/);
	assert.deepEqual(
		form.actions.map((a) => a.label),
		["Produção"],
	);
	assert.equal(free.actions, undefined);
	assert.match(free.text, /Responda no OpenCode/);

	const click = (alert, actionId, token = alert.callback.token) =>
		fetch(alert.callback.url, {
			method: "POST",
			headers: {
				authorization: "Bearer " + token,
				"content-type": "application/json",
			},
			body: JSON.stringify({ actionId, idempotencyKey: alert.idempotencyKey }),
		}).then(async (r) => [r.status, (await r.json()).message]);
	assert.deepEqual(await click(perm, "once", "wrong-token"), [
		410,
		"expirado ou desconhecido",
	]);
	assert.deepEqual(await click(perm, "nope"), [400, "ação desconhecida"]);
	assert.deepEqual(await click(perm, "reject"), [
		200,
		"respondido pelo Discord",
	]);
	assert.deepEqual(
		await click(perm, "once"),
		[410, "expirado ou desconhecido"],
		"single use",
	);
	assert.deepEqual(await click(form, "opt.0"), [
		200,
		"respondido pelo Discord",
	]);
	release();
	await new Promise((resolve) => setTimeout(resolve, 50));
	assert.deepEqual(await click(late, "once"), [
		409,
		"já resolvido no OpenCode",
	]);
	assert.deepEqual(replies, [
		[
			"permission",
			{ sessionID: "ses_h", requestID: "per_1", decision: "reject" },
		],
		["form", { sessionID: "ses_h", formID: "frm_1", answer: { env: "prod" } }],
	]);
	console.log("intervention-alerts rich alerts: ok");
}

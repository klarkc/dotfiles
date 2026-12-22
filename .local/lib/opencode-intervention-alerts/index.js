// OpenCode v2 Promise server plugin: alert a webhook when a session needs a human.
// Disabled by default; see README.md next to this file for enabling it.
//
// Events consumed (OpenCode v2.6.6, packages/schema/src):
// - permission.asked          (permission.ts)    data: Permission.Request {id, sessionID, action, resources, save?}
// - form.created              (form.ts)          data: {form: {id, sessionID, title, fields, metadata?}};
//                                                the question tool asks through it (metadata.kind "question")
// - session.execution.failed  (session-event.ts) data: {sessionID, error: {type, message, status?}}
// - permission.replied        (permission.ts)    data: {sessionID, requestID, reply}
// - form.replied / form.cancelled (form.ts)      data: {id, sessionID, ...}
//
// Permission and question alerts wait `delaySeconds` (default 60) and are
// dropped when the request is answered or cancelled first, so a request the
// human already handled in the TUI never reaches the channel. Errors are sent
// immediately: there is nothing to resolve.
//
// Privacy: the `json` payload never carries message text, question text, tool
// input, error messages or credentials; only a short sanitized summary. The
// `zeroclaw-notify` format (the user's own Discord DM through ZeroClaw) adds,
// with `details`, the question text and a short sanitized excerpt of the
// session's last request and reply; with `actions`, buttons answer the request
// through a loopback callback served by this plugin (see README.md).

import { createServer } from "node:http";
import { randomBytes } from "node:crypto";

const kinds = new Set(["permission", "question", "error"]);
const formats = new Set(["json", "zeroclaw-notify"]);
const headlines = {
	permission: "needs a permission",
	question: "is waiting for an answer",
	error: "stopped with an error",
};

// ZeroClaw's loopback `POST /api/notify` takes `{text, idempotencyKey}`, plus
// optional `actions` and `callback`, and delivers the text (with buttons) to
// its configured channel without a model turn.
const notifyHeadlines = {
	permission: "🔐 OpenCode precisa de permissão",
	question: "❓ OpenCode está esperando uma resposta",
	error: "⚠️ OpenCode parou com erro",
};
const notifyLabels = {
	permission: "Pedido",
	question: "Pergunta",
	error: "Erro",
};

export function notifyBody(body, extra = {}) {
	const session = body.title
		? `"${body.title}" (${body.sessionID ?? "?"})`
		: (body.sessionID ?? "(desconhecida)");
	const lines = [notifyHeadlines[body.kind], `Sessão: ${session}`];
	if (body.directory) lines.push(`Pasta: ${body.directory}`);
	const what = extra.question ?? body.summary;
	if (what) lines.push(`${notifyLabels[body.kind]}: ${what}`);
	if (extra.request) lines.push(`Último pedido: ${extra.request}`);
	if (extra.reply) lines.push(`Contexto: ${extra.reply}`);
	if (extra.note) lines.push(extra.note);
	const result = {
		text: lines.join("\n").slice(0, 2000),
		idempotencyKey: `${body.kind}:${body.requestID ?? body.sessionID}:${body.at}`,
	};
	if (extra.actions?.length && extra.callback) {
		result.actions = extra.actions.map(({ id, label, style }) => ({
			id,
			label,
			style,
		}));
		result.callback = extra.callback;
	}
	return result;
}
const maxSummary = 200;
const maxTimeoutMs = 5_000;
const maxDelaySeconds = 3_600;
// One process-wide registry, so several location instances of this plugin never
// alert the same request twice.
const registry = (globalThis.__opencodeInterventionAlerts ??= {
	seen: new Set(),
	logged: new Set(),
});
// Answerable alerts: callback token -> entry, request ID -> token.
registry.callbacks ??= new Map();
registry.byRequest ??= new Map();

const callbackPath = "/opencode-intervention-alerts/callback";
const callbackTtlMs = 24 * 60 * 60 * 1000;
const maxCallbackBody = 4096;

function reply(response, status, message) {
	response.writeHead(status, { "content-type": "application/json" });
	response.end(JSON.stringify(message ? { message } : {}));
}

async function readBody(request) {
	let size = 0;
	const chunks = [];
	for await (const chunk of request) {
		size += chunk.length;
		if (size > maxCallbackBody) throw new Error("body too large");
		chunks.push(chunk);
	}
	return JSON.parse(Buffer.concat(chunks).toString("utf8") || "{}");
}

// The click on a ZeroClaw button arrives here: `Authorization: Bearer <token>`
// (one random token per alert) and `{actionId}`.
export async function handleCallback(request, response, log = () => {}) {
	if (request.method !== "POST" || request.url !== callbackPath)
		return reply(response, 404);
	const token = (request.headers.authorization ?? "").replace(/^Bearer /, "");
	const entry = token ? registry.callbacks.get(token) : undefined;
	if (!entry) return reply(response, 410, "expirado ou desconhecido");
	let body;
	try {
		body = await readBody(request);
	} catch {
		return reply(response, 400, "corpo inválido");
	}
	if (Date.now() > entry.expires) {
		forget(token);
		return reply(response, 410, "expirado");
	}
	if (entry.resolved) return reply(response, 409, "já resolvido no OpenCode");
	const action = entry.actions.find((item) => item.id === body?.actionId);
	if (!action) return reply(response, 400, "ação desconhecida");
	try {
		await entry.answer(action);
	} catch {
		log(`callback:${entry.requestID}`, `answering ${entry.requestID} failed`);
		return reply(response, 500, "o OpenCode recusou a resposta");
	}
	entry.resolved = true;
	forget(token);
	return reply(response, 200, "respondido pelo Discord");
}

function forget(token) {
	const entry = registry.callbacks.get(token);
	registry.callbacks.delete(token);
	if (entry && registry.byRequest.get(entry.requestID) === token)
		registry.byRequest.delete(entry.requestID);
}

function markResolved(requestID) {
	const token = registry.byRequest.get(requestID);
	const entry = token && registry.callbacks.get(token);
	if (entry) entry.resolved = true;
}

// One loopback listener per server process, started on the first answerable
// alert; the port is random and travels in each alert's callback URL.
function callbackServer(log) {
	registry.server ??= new Promise((resolve, reject) => {
		const server = createServer((request, response) => {
			handleCallback(request, response, log).catch(() => {
				if (!response.headersSent) reply(response, 500);
			});
		});
		server.on("error", reject);
		server.listen(0, "127.0.0.1", () => {
			server.unref();
			resolve(`http://127.0.0.1:${server.address().port}${callbackPath}`);
		});
	}).catch((error) => {
		registry.server = undefined;
		throw error;
	});
	return registry.server;
}

export function registerCallback({ requestID, actions, answer }) {
	const now = Date.now();
	for (const [token, entry] of registry.callbacks)
		if (now > entry.expires) forget(token);
	const token = randomBytes(32).toString("base64url");
	registry.callbacks.set(token, {
		requestID,
		actions,
		answer,
		resolved: false,
		expires: now + callbackTtlMs,
	});
	registry.byRequest.set(requestID, token);
	return token;
}

function remember(set, key, limit = 4096) {
	if (set.has(key)) return false;
	set.add(key);
	if (set.size > limit) set.delete(set.values().next().value);
	return true;
}

// Keep the permission type and pattern but drop anything that may be a secret.
export function sanitize(text) {
	return (
		String(text)
			.replace(/[\u0000-\u001f\u007f]+/g, " ")
			// URL userinfo, query and fragment can carry tokens.
			.replace(/\b([a-z][a-z0-9+.-]*:\/\/)[^\s/@]*@/gi, "$1")
			.replace(/(\b[a-z][a-z0-9+.-]*:\/\/[^\s?#]*)[?#]\S*/gi, "$1")
			.replace(/\b(bearer|basic|token)\s+\S+/gi, "$1 [redacted]")
			.replace(
				/\b([\w.-]*(?:key|token|secret|passw(?:or)?d|pwd|auth|cookie|session|credential)[\w.-]*)\s*([=:])\s*\S+/gi,
				"$1$2[redacted]",
			)
			.replace(/--?(password|token|secret|key)(\s+|=)\S+/gi, "--$1$2[redacted]")
			// Long opaque strings (API keys, JWTs, hashes) are never useful to a human here.
			.replace(/[A-Za-z0-9_\-+/=.]{32,}/g, "[redacted]")
			.replace(/\s+/g, " ")
			.trim()
	);
}

function clip(text) {
	return text.length > maxSummary ? text.slice(0, maxSummary - 1) + "…" : text;
}

const maxContext = 300;

// A short, sanitized, single-line excerpt; the tail of a reply carries the
// part that led to the request.
export function excerpt(text, limit = maxContext, tail = false) {
	const clean = sanitize(text ?? "");
	if (clean.length <= limit) return clean;
	return tail
		? "…" + clean.slice(clean.length - limit + 1)
		: clean.slice(0, limit - 1) + "…";
}

function textOf(message) {
	if (typeof message?.text === "string") return message.text;
	const content = Array.isArray(message?.content) ? message.content : [];
	return content
		.filter((part) => part?.type === "text" && typeof part.text === "string")
		.map((part) => part.text)
		.join(" ");
}

// Last user request and last assistant text before the alert.
export function contextOf(messages) {
	let request = "";
	let reply = "";
	for (const message of Array.isArray(messages) ? messages : []) {
		const text = textOf(message).trim();
		if (!text) continue;
		if (message.type === "user") request = text;
		if (message.type === "assistant") reply = text;
	}
	return {
		request: request ? excerpt(request, 150) : undefined,
		reply: reply ? excerpt(reply, maxContext, true) : undefined,
	};
}

const permissionActions = [
	{ id: "once", label: "Permitir uma vez", style: "success", decision: "once" },
	{
		id: "always",
		label: "Sempre permitir",
		style: "primary",
		decision: "always",
	},
	{ id: "reject", label: "Negar", style: "danger", decision: "reject" },
];

// Buttons for a form only when it is one choice: a single string field with
// 1-5 options, or a single boolean field.
export function formActions(form) {
	const fields = Array.isArray(form?.fields) ? form.fields : [];
	if (fields.length !== 1) return [];
	const field = fields[0];
	if (field.type === "boolean")
		return [
			{
				id: "yes",
				label: "Sim",
				style: "success",
				key: field.key,
				value: true,
			},
			{
				id: "no",
				label: "Não",
				style: "secondary",
				key: field.key,
				value: false,
			},
		];
	const options = Array.isArray(field.options) ? field.options : [];
	if (field.type !== "string" || options.length < 1 || options.length > 5)
		return [];
	return options.map((option, index) => ({
		id: `opt.${index}`,
		label: excerpt(option.label || option.value, 80) || `Opção ${index + 1}`,
		style: "primary",
		key: field.key,
		value: option.value,
	}));
}

export function formQuestion(form) {
	const fields = Array.isArray(form?.fields) ? form.fields : [];
	const parts = [
		form?.title,
		...fields.map((f) => f.title ?? f.description),
	].filter((part) => typeof part === "string" && part.trim());
	return parts.length ? excerpt(parts.join(" — "), maxContext) : undefined;
}

function permissionSummary(data) {
	const pattern = (
		Array.isArray(data.save) && data.save.length
			? data.save
			: (data.resources ?? [])
	).join(", ");
	return clip(sanitize(`${data.action}${pattern ? " " + pattern : ""}`));
}

export function parseOptions(options = {}) {
	let url;
	try {
		url = new URL(options.webhook);
	} catch {
		throw new Error(
			"opencode-intervention-alerts requires an absolute http(s) webhook URL",
		);
	}
	if (!/^https?:$/.test(url.protocol))
		throw new Error("opencode-intervention-alerts webhook must be http(s)");
	if (url.username || url.password) {
		throw new Error(
			"opencode-intervention-alerts webhook must not embed credentials; use tokenEnv",
		);
	}
	const list = (value, fallback) => {
		if (value === undefined) return fallback;
		if (
			!Array.isArray(value) ||
			value.some((item) => typeof item !== "string")
		) {
			throw new Error(
				"opencode-intervention-alerts list options must be arrays of strings",
			);
		}
		return value;
	};
	if (
		options.tokenEnv !== undefined &&
		(typeof options.tokenEnv !== "string" ||
			!/^[A-Za-z_]\w*$/.test(options.tokenEnv))
	) {
		throw new Error(
			"opencode-intervention-alerts tokenEnv must be an environment variable name",
		);
	}
	const timeoutMs = options.timeoutMs ?? maxTimeoutMs;
	if (
		!Number.isInteger(timeoutMs) ||
		timeoutMs < 100 ||
		timeoutMs > maxTimeoutMs
	) {
		throw new Error(
			"opencode-intervention-alerts timeoutMs must be an integer between 100 and 5000",
		);
	}
	const enabled = list(options.kinds, [...kinds]);
	if (enabled.some((kind) => !kinds.has(kind)))
		throw new Error("opencode-intervention-alerts unknown kind");
	const format = options.format ?? "json";
	if (!formats.has(format))
		throw new Error(
			"opencode-intervention-alerts format must be json or zeroclaw-notify",
		);
	const delaySeconds = options.delaySeconds ?? 60;
	if (
		!Number.isInteger(delaySeconds) ||
		delaySeconds < 0 ||
		delaySeconds > maxDelaySeconds
	) {
		throw new Error(
			"opencode-intervention-alerts delaySeconds must be an integer between 0 and 3600",
		);
	}
	const rich = format === "zeroclaw-notify";
	for (const key of ["details", "actions"]) {
		if (options[key] !== undefined && typeof options[key] !== "boolean")
			throw new Error(`opencode-intervention-alerts ${key} must be a boolean`);
		if (options[key] && !rich)
			throw new Error(
				`opencode-intervention-alerts ${key} requires format zeroclaw-notify`,
			);
	}
	return {
		webhook: url.href,
		format,
		delaySeconds,
		details: options.details ?? rich,
		actions: options.actions ?? rich,
		tokenEnv: options.tokenEnv,
		timeoutMs,
		kinds: new Set(enabled),
		// Exclusion rule (any match skips the whole session tree):
		skipClients: list(options.skipClients, ["acp"]),
		skipTitlePrefixes: list(options.skipTitlePrefixes, []),
		skipMetadataKeys: list(options.skipMetadataKeys, [
			"opencode.acp.additionalDirectories",
		]),
	};
}

export function createPlugin(
	deliver = globalThis.fetch,
	timers = { set: globalThis.setTimeout, clear: globalThis.clearTimeout },
) {
	return {
		id: "opencode-intervention-alerts",
		async setup(ctx) {
			const config = parseOptions(ctx.options);
			// `opencode acp` sets OPENCODE_CLIENT=acp and spawns its own server, which
			// inherits it: every session in such a process is driven by an ACP client.
			if (config.skipClients.includes(process.env.OPENCODE_CLIENT ?? ""))
				return;

			function logOnce(key, message) {
				if (remember(registry.logged, key))
					console.error("opencode-intervention-alerts: " + message);
			}

			// Fail visibly, then degrade: an OpenCode without these APIs gets
			// plain alerts instead of broken buttons.
			if (
				config.actions &&
				(typeof ctx.permission?.reply !== "function" ||
					typeof ctx.session?.form?.reply !== "function")
			) {
				config.actions = false;
				logOnce(
					"actions",
					"permission/form reply APIs unavailable; alerts without buttons",
				);
			}
			if (config.details && typeof ctx.session?.context !== "function") {
				config.details = false;
				logOnce(
					"details",
					"session context API unavailable; alerts without context",
				);
			}

			async function root(sessionID) {
				let session = await ctx.session.get({ sessionID });
				for (let depth = 0; session?.parentID && depth < 16; depth++) {
					session = await ctx.session.get({ sessionID: session.parentID });
				}
				return session;
			}

			function skipped(session) {
				const title = session?.title ?? "";
				if (config.skipTitlePrefixes.some((prefix) => title.startsWith(prefix)))
					return true;
				const metadata = session?.metadata ?? {};
				return config.skipMetadataKeys.some((key) =>
					Object.hasOwn(metadata, key),
				);
			}

			async function post(body) {
				const headers = { "content-type": "application/json" };
				if (config.tokenEnv) {
					const token = process.env[config.tokenEnv];
					if (token) headers.authorization = "Bearer " + token;
					else
						logOnce(
							"token",
							`${config.tokenEnv} is unset; alerting without a bearer token`,
						);
				}
				let lastError;
				for (let attempt = 0; attempt < 2; attempt++) {
					try {
						const response = await deliver(config.webhook, {
							method: "POST",
							headers,
							body: JSON.stringify(body),
							redirect: "error",
							signal: AbortSignal.timeout(config.timeoutMs),
						});
						await response.body?.cancel().catch(() => {});
						if (response.ok) return;
						lastError = new Error(`webhook answered HTTP ${response.status}`);
						if (response.status < 500) break;
					} catch (error) {
						lastError = new Error(
							error?.name === "TimeoutError"
								? "webhook timed out"
								: "webhook unreachable",
						);
					}
				}
				throw lastError;
			}

			async function richExtras(kind, sessionID, requestID, source) {
				const extra = {};
				if (config.details && typeof sessionID === "string") {
					try {
						Object.assign(
							extra,
							contextOf(await ctx.session.context({ sessionID })),
						);
					} catch {
						logOnce("context", "session context unavailable for alerts");
					}
					if (kind === "question") extra.question = formQuestion(source);
				}
				if (!config.actions || kind === "error" || !requestID) return extra;
				const actions =
					kind === "permission" ? permissionActions : formActions(source);
				if (!actions.length) {
					extra.note = "Responda no OpenCode (a pergunta não cabe em botões).";
					return extra;
				}
				const answer =
					kind === "permission"
						? (action) =>
								ctx.permission.reply({
									sessionID,
									requestID,
									decision: action.decision,
								})
						: (action) =>
								ctx.session.form.reply({
									sessionID,
									formID: requestID,
									answer: { [action.key]: action.value },
								});
				try {
					const url = await callbackServer(logOnce);
					const token = registerCallback({ requestID, actions, answer });
					extra.actions = actions;
					extra.callback = { url, token };
				} catch {
					logOnce(
						"callback",
						"callback listener unavailable; alerts without buttons",
					);
				}
				return extra;
			}

			async function alert(kind, event, sessionID, requestID, summary, source) {
				if (!config.kinds.has(kind)) return;
				if (!remember(registry.seen, `${kind}:${requestID ?? event.id}`))
					return;
				let session;
				if (typeof sessionID === "string" && sessionID.startsWith("ses")) {
					try {
						session = await root(sessionID);
					} catch {
						session = undefined;
					}
					if (skipped(session)) return;
				}
				const body = {
					kind,
					sessionID: typeof sessionID === "string" ? sessionID : null,
					title: session?.title ? clip(sanitize(session.title)) : null,
					directory:
						session?.location?.directory ?? event.location?.directory ?? null,
					requestID: requestID ?? null,
					summary,
					at: new Date(
						Number.isFinite(event.created) ? event.created : Date.now(),
					).toISOString(),
				};
				try {
					await post(
						config.format === "zeroclaw-notify"
							? notifyBody(
									body,
									await richExtras(kind, sessionID, requestID, source),
								)
							: body,
					);
				} catch (error) {
					logOnce(
						`delivery:${body.sessionID}`,
						`${kind} alert for ${body.sessionID} not delivered: ${error.message}`,
					);
				}
			}

			// requestID -> timer of an alert waiting for its delay to pass.
			const pending = new Map();

			function later(requestID, send) {
				if (config.delaySeconds === 0 || !requestID) return send();
				if (pending.has(requestID)) return;
				const timer = timers.set(() => {
					pending.delete(requestID);
					Promise.resolve(send()).catch(() =>
						logOnce("handler", "an event could not be processed"),
					);
				}, config.delaySeconds * 1000);
				timer?.unref?.();
				pending.set(requestID, timer);
			}

			function resolved(requestID) {
				markResolved(requestID);
				const timer = pending.get(requestID);
				if (timer === undefined) return;
				timers.clear(timer);
				pending.delete(requestID);
			}

			function handle(event) {
				if (
					event.location &&
					ctx.location &&
					(event.location.directory !== ctx.location.directory ||
						event.location.workspaceID !== ctx.location.workspaceID)
				)
					return;
				const data = event.data ?? {};
				if (event.type === "permission.replied")
					return resolved(data.requestID);
				if (event.type === "form.replied" || event.type === "form.cancelled")
					return resolved(data.id);
				if (event.type === "permission.asked") {
					return later(data.id, () =>
						alert(
							"permission",
							event,
							data.sessionID,
							data.id,
							permissionSummary(data),
							data,
						),
					);
				}
				if (event.type === "form.created" && data.form) {
					const form = data.form;
					const fields = Array.isArray(form.fields) ? form.fields.length : 0;
					const what = form.metadata?.kind === "question" ? "question" : "form";
					return later(form.id, () =>
						alert(
							"question",
							event,
							form.sessionID,
							form.id,
							`${what} pending (${fields} field${fields === 1 ? "" : "s"})`,
							form,
						),
					);
				}
				if (event.type === "session.execution.failed") {
					const error = data.error ?? {};
					const summary = clip(
						sanitize(
							`stopped with ${error.type ?? "error"}` +
								(error.status ? ` (HTTP ${error.status})` : ""),
						),
					);
					return alert("error", event, data.sessionID, undefined, summary);
				}
			}

			const controller = new AbortController();
			(async () => {
				for await (const event of ctx.event.subscribe({
					types: [
						"permission.asked",
						"permission.replied",
						"form.created",
						"form.replied",
						"form.cancelled",
						"session.execution.failed",
					],
					signal: controller.signal,
				})) {
					// Never await delivery here: a slow webhook must not hold back events.
					Promise.resolve(handle(event)).catch(() =>
						logOnce("handler", "an event could not be processed"),
					);
				}
			})().catch((error) => {
				if (!controller.signal.aborted) {
					logOnce(
						"subscribe",
						"server events unavailable: " +
							(error instanceof Error ? error.message : String(error)),
					);
				}
			});
		},
	};
}

export default createPlugin();

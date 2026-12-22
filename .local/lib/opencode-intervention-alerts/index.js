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
// Privacy: the payload never carries message text, question text, tool input,
// error messages or credentials; only a short sanitized summary.

const kinds = new Set(["permission", "question", "error"]);
const formats = new Set(["json", "zeroclaw-notify"]);
const headlines = {
	permission: "needs a permission",
	question: "is waiting for an answer",
	error: "stopped with an error",
};

// ZeroClaw's loopback `POST /api/notify` takes `{text, idempotencyKey}` and
// delivers the text to its configured channel without a model turn.
export function notifyBody(body) {
	const where = [body.title ? `"${body.title}"` : null, body.directory]
		.filter(Boolean)
		.join(" in ");
	const lines = [
		`OpenCode session ${body.sessionID ?? "(unknown)"} ${headlines[body.kind]}${where ? ": " + where : ""}`,
	];
	if (body.summary) lines.push(body.summary);
	return {
		text: lines.join("\n").slice(0, 2000),
		idempotencyKey: `${body.kind}:${body.requestID ?? body.sessionID}:${body.at}`,
	};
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
	return {
		webhook: url.href,
		format,
		delaySeconds,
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

			async function alert(kind, event, sessionID, requestID, summary) {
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
						config.format === "zeroclaw-notify" ? notifyBody(body) : body,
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

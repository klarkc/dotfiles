/* Thin policy adapter over Firefox Bridge's existing authenticated leases.
 * It is a cooperative same-user boundary, not a sandbox against local code. */
import { pathToFileURL } from "node:url";

export const MARKER = "about:blank#agent-browser-workspace";
export const ALLOWED = new Set([
	"acquire_tab",
	"close_tab",
	"list_tabs",
	"navigate",
	"read_page",
	"read_article",
	"list_elements",
	"list_frames",
	"click",
	"type",
	"select_option",
	"press_key",
	"scroll_to",
	"hover",
	"wait_for",
	"go_back",
	"go_forward",
	"screenshot",
]);
const error = (code) => ({ ok: false, error: code });
function webUrl(url) {
	if (url == null || url === "about:blank") return true;
	try {
		const u = new URL(url);
		return (
			["http:", "https:"].includes(u.protocol) && !u.username && !u.password
		);
	} catch {
		return false;
	}
}

export class ManagedBridge {
	constructor(client) {
		this.client = client;
		this.owned = new Set();
		this.generation = 0;
		client.on("session-reset", () => {
			this.generation++;
			this.owned.clear();
		});
	}
	async call(args) {
		const generation = this.generation;
		const session = this.client.sessionId;
		if (!ALLOWED.has(args.type) && args.type !== "payload-read")
			return error("tool_not_allowed");
		if (args.type === "payload-read") return this.client.call(args); // upstream authenticates the handle owner
		const all = await this.client.call({ type: "list_tabs" });
		if (generation !== this.generation || session !== this.client.sessionId)
			return error("session_reset");
		if (!all.ok) return error(all.error || "browser_unavailable");
		const markers = all.tabs.filter(
			(tab) =>
				tab.url === MARKER &&
				!tab.incognito &&
				tab.cookieStoreId === "firefox-default" &&
				!tab.leasedBy,
		);
		if (markers.length !== 1)
			return error("automation_window_missing_or_ambiguous");
		const window = markers[0].windowId;
		// Only a separately designated background window can be used. Firefox
		// Bridge 0.3.25 creates ACTIVE tabs within the target window.
		if (all.focusedWindowId === window)
			return error("automation_window_in_use");
		const owned = all.tabs.filter(
			(tab) =>
				this.owned.has(tab.id) &&
				tab.leasedBy === session &&
				tab.windowId === window,
		);
		if (args.type === "list_tabs") {
			return {
				ok: true,
				tabs: owned.map(({ id, url, title }) => ({ id, url, title })),
			};
		}
		if (args.type === "acquire_tab") {
			if (
				args.tabId != null ||
				args.windowId != null ||
				args.cookieStoreId != null ||
				!webUrl(args.url)
			)
				return error("new_web_tab_only");
			const result = await this.client.call({
				type: "acquire_tab",
				url: args.url || "about:blank",
				windowId: window,
			});
			if (generation !== this.generation || session !== this.client.sessionId)
				return error("session_reset_unknown_outcome");
			if (result.ok) {
				if (result.windowId !== window)
					return error("unexpected_window_unknown_outcome");
				this.owned.add(result.tabId);
			}
			return result;
		}
		if (!owned.some((tab) => tab.id === args.tabId)) return error("not_owned");
		if (args.type === "navigate" && !webUrl(args.url))
			return error("web_url_required");
		if (args.type === "type" && args.mode === "paste")
			return error("clipboard_not_allowed");
		if (args.type === "wait_for" && (args.timeoutMs || 0) > 10000)
			return error("wait_limit_10s");
		const result = await this.client.call(args);
		if (generation !== this.generation || session !== this.client.sessionId)
			return error("session_reset_unknown_outcome");
		if (result.ok && args.type === "close_tab") this.owned.delete(args.tabId);
		return result;
	}
}

async function main() {
	// Unique, explicit process argument prevents MCPorter's alias-independent
	// pooling from combining parallel executions with the same configuration.
	if (!/^[a-f0-9]{32}$/.test(process.argv[2] || ""))
		throw new Error("invalid execution id");
	const { McpServer } = await import("@modelcontextprotocol/sdk/server/mcp.js");
	const { StdioServerTransport } =
		await import("@modelcontextprotocol/sdk/server/stdio.js");
	const { bridgeDir } =
		await import("@firefox-bridge/native-host/src/bridge-dir.js");
	const { BridgeClient } = await import("./bridge-client.js");
	const { registerTools } = await import("./tools.js");
	const client = new BridgeClient({ socketDir: bridgeDir() });
	await client.connect();
	const guard = new ManagedBridge(client);
	const server = new McpServer({
		name: "managed-firefox-bridge",
		version: "0.1.0",
	});
	// Reuse upstream tools and schemas; publish no history, global dialogs,
	// console/network capture, clipboard, policy mutation or code execution.
	registerTools(
		{
			registerTool(name, spec, handler) {
				if (!ALLOWED.has(name)) return;
				if (name === "acquire_tab") {
					spec = {
						...spec,
						description:
							"Open a new leased web tab in the designated background window.",
						inputSchema: { url: spec.inputSchema.url },
					};
				}
				if (name === "list_tabs") {
					spec = {
						...spec,
						description:
							"List only tabs created by this execution and still leased to it.",
					};
				}
				server.registerTool(name, spec, handler);
			},
		},
		guard,
	);
	const transport = new StdioServerTransport();
	await server.connect(transport);
	const originalClose = transport.onclose;
	transport.onclose = () => {
		client.close();
		originalClose?.();
	};
}
if (
	process.argv[1] &&
	import.meta.url === pathToFileURL(process.argv[1]).href
) {
	main().catch(() => {
		// Do not print token paths, page contents, or potentially sensitive URLs.
		process.stderr.write(
			"managed Firefox Bridge unavailable; check human activation and local service\n",
		);
		process.exit(1);
	});
}

import { EventEmitter } from "node:events";
import assert from "node:assert/strict";
import { test } from "node:test";
import { ManagedBridge, MARKER, ALLOWED } from "../firefox-bridge-session.mjs";

// Synthetic fixture only, never any running browser/profile.
class FakeClient extends EventEmitter {
	constructor(shared, sessionId) {
		super();
		this.shared = shared;
		this.sessionId = sessionId;
	}
	async call(args) {
		const s = this.shared;
		if (args.type === "list_tabs")
			return { ok: true, focusedWindowId: s.focus, tabs: s.tabs };
		if (args.type === "acquire_tab") {
			const id = s.next++;
			s.tabs.push({
				id,
				url: args.url,
				windowId: args.windowId,
				leasedBy: this.sessionId,
			});
			return { ok: true, tabId: id, windowId: args.windowId };
		}
		const t = s.tabs.find((tab) => tab.id === args.tabId);
		if (!t || t.leasedBy !== this.sessionId)
			return { ok: false, error: "not_leased" };
		if (args.type === "close_tab") s.tabs = s.tabs.filter((tab) => tab !== t);
		return { ok: true };
	}
}
const fixture = () => ({
	focus: 1,
	next: 10,
	tabs: [
		{ id: 1, url: "https://example.invalid/private", windowId: 1 },
		{ id: 2, url: MARKER, windowId: 2, cookieStoreId: "firefox-default" },
	],
});
test("parallel sessions may operate own tabs without seeing or acquiring others", async () => {
	const s = fixture();
	const a = new ManagedBridge(new FakeClient(s, "a"));
	const b = new ManagedBridge(new FakeClient(s, "b"));
	const [x, y] = await Promise.all([
		a.call({ type: "acquire_tab", url: "https://example.com/a" }),
		b.call({ type: "acquire_tab", url: "https://example.com/b" }),
	]);
	assert.equal(x.ok, true);
	assert.equal(y.ok, true);
	assert.notEqual(x.tabId, y.tabId);
	assert.equal((await a.call({ type: "read_page", tabId: x.tabId })).ok, true);
	assert.equal(
		(await b.call({ type: "read_page", tabId: x.tabId })).error,
		"not_owned",
	);
	assert.equal(
		(await b.call({ type: "close_tab", tabId: 1 })).error,
		"not_owned",
	);
	assert.equal(
		(await b.call({ type: "acquire_tab", tabId: x.tabId })).error,
		"new_web_tab_only",
	);
	assert.deepEqual(
		(await a.call({ type: "list_tabs" })).tabs.map((t) => t.id),
		[x.tabId],
	);
	assert.equal((await a.call({ type: "close_tab", tabId: x.tabId })).ok, true);
	assert.equal((await b.call({ type: "read_page", tabId: y.tabId })).ok, true);
});
test("no activation, global history, code, clipboard or existing-tab access", async () => {
	const s = fixture();
	const a = new ManagedBridge(new FakeClient(s, "a"));
	for (const type of [
		"activate_tab",
		"discard_tab",
		"search_history",
		"upload_file",
		"start_network",
		"respond_dialog",
		"eval_page",
		"add_dialog_whitelist",
	]) {
		assert.equal(ALLOWED.has(type), false);
		assert.equal((await a.call({ type })).error, "tool_not_allowed");
	}
	const x = await a.call({ type: "acquire_tab" });
	assert.equal(
		(await a.call({ type: "type", tabId: x.tabId, mode: "paste" })).error,
		"clipboard_not_allowed",
	);
	assert.equal(
		(
			await a.call({
				type: "navigate",
				tabId: x.tabId,
				url: "file:///etc/passwd",
			})
		).error,
		"web_url_required",
	);
	assert.equal(
		(await a.call({ type: "wait_for", tabId: x.tabId, timeoutMs: 30000 }))
			.error,
		"wait_limit_10s",
	);
});
test("window marker must be unique, normal and out of focus; moved tabs fail closed", async () => {
	const s = fixture();
	const a = new ManagedBridge(new FakeClient(s, "a"));
	const x = await a.call({ type: "acquire_tab" });
	s.focus = 2;
	assert.equal(
		(await a.call({ type: "acquire_tab" })).error,
		"automation_window_in_use",
	);
	s.focus = 1;
	s.tabs.push({ ...s.tabs[1], id: 3, windowId: 3 });
	assert.equal(
		(await a.call({ type: "acquire_tab" })).error,
		"automation_window_missing_or_ambiguous",
	);
	s.tabs = s.tabs.filter((t) => t.id !== 3);
	s.tabs.find((t) => t.id === x.tabId).windowId = 1;
	assert.equal(
		(await a.call({ type: "close_tab", tabId: x.tabId })).error,
		"not_owned",
	);
});
test("lost connection invalidates old ownership; never re-acquires an unknown outcome", async () => {
	const s = fixture();
	const c = new FakeClient(s, "a");
	const a = new ManagedBridge(c);
	const x = await a.call({ type: "acquire_tab" });
	c.emit("session-reset");
	c.sessionId = "b";
	assert.equal(
		(await a.call({ type: "read_page", tabId: x.tabId })).error,
		"not_owned",
	);
	const y = await a.call({ type: "acquire_tab" });
	assert.notEqual(x.tabId, y.tabId);
});

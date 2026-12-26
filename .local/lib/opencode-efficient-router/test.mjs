import assert from "node:assert/strict";
import { test } from "node:test";
import plugin, { modeFromConfig, route } from "./index.js";

test("recognizes the default profile without a local mode marker", () => {
	const config = {
		model: "openai/gpt-6.1-terra",
		small_model: "openai/gpt-6-luna",
		agent: { plan: { model: "openai/gpt-6.2-sol" } },
	};
	assert.equal(modeFromConfig(config), "gpt-efficient");
	assert.equal(modeFromConfig({ ...config, small_model: "vllm/local" }), "");
	assert.equal(modeFromConfig({}), "");
});

test("registers the OpenCode V2 model resolution hook", async () => {
	let name, callback;
	await plugin.setup({
		session: {
			hook: async (n, cb) => {
				name = n;
				callback = cb;
			},
		},
	});
	assert.equal(name, "experimental.model.resolve");
	assert.equal(typeof callback, "function");
});

for (const [agent, model, variant] of [
	["plan", "gpt-6.2-sol", "medium"],
	["build", "gpt-6.1-terra", "medium"],
	["general", "gpt-6-luna", "low"],
	["explore", "gpt-6-luna", "none"],
	["summary", "gpt-6-luna", "low"],
	["zeroclaw", "gpt-6-luna", "low"],
]) {
	test(`routes ${agent} regardless of selected OpenAI model`, () => {
		const event = {
			agent,
			kind: "primary",
			model: { providerID: "openai", id: "other" },
		};
		route(event, "gpt-efficient");
		assert.deepEqual(event.model, { providerID: "openai", id: model, variant });
	});
}

test("routes title generation to Luna", () => {
	const event = {
		agent: "plan",
		kind: "title",
		model: { providerID: "openai", id: "other" },
	};
	route(event, "gpt-efficient");
	assert.deepEqual(event.model, {
		providerID: "openai",
		id: "gpt-6-luna",
		variant: "none",
	});
});

test("compaction follows the agent rather than the persisted session selection", () => {
	const event = {
		agent: "plan",
		kind: "compaction",
		model: { providerID: "openai", id: "gpt-6.1-terra" },
	};
	route(event, "gpt-efficient");
	assert.equal(event.model.id, "gpt-6.2-sol");
});

test("other profiles, providers, and unknown agents are not changed", () => {
	for (const [mode, providerID, agent] of [
		["claude-max", "openai", "build"],
		["gpt-efficient", "claude-agent", "build"],
		["gpt-efficient", "openai", "other"],
	]) {
		const event = {
			agent,
			kind: "primary",
			model: { providerID, id: "original" },
		};
		route(event, mode);
		assert.deepEqual(event.model, { providerID, id: "original" });
	}
});

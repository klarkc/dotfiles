// OpenCode V2's session model persists when switching primary agents.
// Route only native OpenAI requests while this opt-in profile is selected.
import { readFile } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";

const routes = {
	plan: ["gpt-6.2-sol", "medium"],
	build: ["gpt-6.1-terra", "medium"],
	general: ["gpt-6-luna", "low"],
	explore: ["gpt-6-luna", "none"],
	summary: ["gpt-6-luna", "low"],
	title: ["gpt-6-luna", "none"],
	zeroclaw: ["gpt-6-luna", "low"],
};

export function route(event, mode) {
	if (mode !== "gpt-efficient" || event.model.providerID !== "openai") return;
	const target = event.kind === "title" ? routes.title : routes[event.agent];
	if (!target) return;
	event.model = { providerID: "openai", id: target[0], variant: target[1] };
}

export default {
	id: "gpt-efficient-router",
	async setup(ctx) {
		const marker = join(homedir(), ".config", "opencode", ".llm-primary-mode");
		await ctx.session.hook("experimental.model.resolve", async (event) => {
			let mode;
			try {
				mode = (await readFile(marker, "utf8")).trim();
			} catch (error) {
				if (error.code === "ENOENT") return;
				throw error;
			}
			route(event, mode);
		});
	},
};

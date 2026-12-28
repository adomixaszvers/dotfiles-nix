import { Plugin } from "@opencode/plugin";

// Injects environment variables into every shell command the agent runs.
// The values come from the plugin options in opencode.json.
export default Plugin.define({
  id: "agent-env",
  async setup(ctx) {
    const env = (ctx.options.env ?? {}) as Record<string, string>;
    await ctx.shell.hook("create.before", (event) => {
      Object.assign(event.env, env);
    });
  },
});

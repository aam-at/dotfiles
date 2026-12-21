// Hides code comments from pi and omp: all logic lives in `strip-comments hook pi`.
import { spawnSync } from "node:child_process";

const BIN = `${process.env.HOME}/.local/bin/strip-comments`;

function ask(payload: object): any {
  const r = spawnSync(BIN, ["hook", "pi"], { input: JSON.stringify(payload), encoding: "utf8", timeout: 10000 });
  try {
    return JSON.parse(r.stdout || "{}");
  } catch {
    return {};
  }
}

export default function (pi: any) {
  pi.on("tool_call", async (event: any, ctx: any) => {
    const out = ask({ event: "tool_call", id: event.toolCallId, tool: event.toolName, input: event.input, cwd: ctx?.cwd ?? process.cwd() });
    if (out.block) return { block: true, reason: out.block };
    if (!out.input) return;
    Object.assign(event.input, out.input); // pi reads the mutated input, omp the returned one
    return { input: event.input };
  });
  pi.on("tool_result", async (event: any, ctx: any) => {
    const content = event.content ?? [];
    const textOnly = content.length > 0 && content.every((c: any) => c.type === "text");
    const text = textOnly ? content.map((c: any) => c.text).join("\n") : "";
    const out = ask({ event: "tool_result", id: event.toolCallId, tool: event.toolName, input: event.input, text, cwd: ctx?.cwd ?? process.cwd() });
    if (textOnly && typeof out.text === "string") return { content: [{ type: "text", text: out.text }] };
  });
}

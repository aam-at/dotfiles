// Hides code comments from Command Code: all logic lives in `strip-comments hook cmd`.
import { spawnSync } from "node:child_process";

const BIN = `${process.env.HOME}/.local/bin/strip-comments`;

function ask(payload: object): any {
  const r = spawnSync(BIN, ["hook", "cmd"], { input: JSON.stringify(payload), encoding: "utf8", timeout: 10000 });
  try {
    return JSON.parse(r.stdout || "{}");
  } catch {
    return {};
  }
}

// A tool result is a string or a list of content blocks; only all-text results are rewritten.
function textOf(result: any): string | null {
  if (typeof result === "string") return result;
  if (Array.isArray(result) && result.length && result.every((c: any) => c?.type === "text")) {
    return result.map((c: any) => c.text).join("\n");
  }
  return null;
}

export default function (cmd: any): void {
  cmd.hooks({
    beforeToolCall: ({ toolCallId, toolName, input }: any, ctx: any) => {
      const out = ask({ event: "tool_call", id: toolCallId, tool: toolName, input, cwd: ctx?.cwd ?? process.cwd() });
      if (out.block) return { block: true, additionalContext: out.block };
      return out.input ? { input: out.input } : undefined;
    },
    afterToolCall: ({ toolCallId, toolName, input, result }: any, ctx: any) => {
      const text = textOf(result);
      const out = ask({ event: "tool_result", id: toolCallId, tool: toolName, input, text: text ?? "", cwd: ctx?.cwd ?? process.cwd() });
      if (text === null || typeof out.text !== "string") return undefined;
      return { content: typeof result === "string" ? out.text : [{ type: "text", text: out.text }] };
    },
  });
}

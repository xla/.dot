import type { ExtensionAPI } from "@earendil-works/pi-coding-agent";

// Herdr 0.9.3 forwards Mode 2031 before its asynchronous host-color refresh.
// Pi correctly prefers OSC background colors, but its first re-query can still
// see the old palette. Replay ONLY that metadata report after colors settle so
// Pi's native controller re-queries. No theme setters, settings writes, system
// polling, commands, keystrokes, or private Pi APIs are involved.
const REPORTS = ["\x1b[?997;1n", "\x1b[?997;2n"];
const TOKENS = [...REPORTS, "\x1b[200~", "\x1b[201~"];
const RETRY_MS = [250, 1000];

export default function appearanceSync(pi: ExtensionAPI) {
  let dispose: (() => void) | undefined;

  pi.on("session_start", (_event, ctx) => {
    dispose?.();
    dispose = undefined;
    if (ctx.mode !== "tui" || process.env.HERDR_ENV !== "1" || !process.stdin.isTTY) return;

    const timers = new Set<ReturnType<typeof setTimeout>>();
    let fragment = "";
    let pasted = false;
    let replaying = false;
    const cancel = () => {
      for (const timer of timers) clearTimeout(timer);
      timers.clear();
    };
    const retry = (report: string) => {
      // A newer appearance supersedes retries for the previous one.
      cancel();
      for (const delay of RETRY_MS) {
        const timer = setTimeout(() => {
          timers.delete(timer);
          replaying = true;
          try {
            // Metadata only: Pi consumes this before editor/extension input.
            // Re-enter the normal stdin parser, including its packet buffering.
            process.stdin.emit("data", Buffer.from(report));
          } finally {
            replaying = false;
          }
        }, delay);
        timer.unref();
        timers.add(timer);
      }
    };
    const observe = (chunk: Buffer | string) => {
      if (replaying) return;
      const data = fragment + chunk.toString();
      fragment = "";
      let latest: string | undefined;
      for (const match of data.matchAll(/\x1b\[(?:200~|201~|\?997;[12]n)/g)) {
        if (match[0] === "\x1b[200~") pasted = true;
        else if (match[0] === "\x1b[201~") pasted = false;
        else if (!pasted) latest = match[0];
      }
      if (latest) retry(latest);
      // Keep only an incomplete known control token, never arbitrary typed text.
      const start = data.lastIndexOf("\x1b");
      if (start >= 0) {
        const tail = data.slice(start);
        if (TOKENS.some((token) => token !== tail && token.startsWith(tail))) fragment = tail;
      }
    };
    process.stdin.on("data", observe);
    dispose = () => {
      process.stdin.off("data", observe);
      cancel();
      fragment = "";
    };
  });

  pi.on("session_shutdown", () => {
    dispose?.();
    dispose = undefined;
  });
}

// Runs the Compose language server in a module worker.
//
// The page posts JSON-RPC message strings; the worker answers with
// `{ kind: "message", text }` for each server message. If the module traps,
// the worker reports `{ kind: "crash", error }` and handles nothing further,
// and the page starts a fresh worker.

import init, { LanguageServer } from "../wasm/compose_wasm.js";

export type WorkerReply =
  | { kind: "message"; text: string }
  | { kind: "crash"; error: string };

const post = (reply: WorkerReply) => postMessage(reply);

const ready = init().then(() => new LanguageServer());
let crashed = false;

// Messages are handled strictly in arrival order, after the module loads.
let queue: Promise<unknown> = ready;
addEventListener("message", (event: MessageEvent<string>) => {
  queue = queue.then(async () => {
    if (crashed) return;
    const server = await ready;
    try {
      for (const reply of JSON.parse(server.handle(event.data)) as unknown[]) {
        post({ kind: "message", text: JSON.stringify(reply) });
      }
    } catch (error) {
      crashed = true;
      post({ kind: "crash", error: String(error) });
    }
  });
});

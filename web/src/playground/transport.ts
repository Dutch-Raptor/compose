// Connects @codemirror/lsp-client to the language server worker.

import type { LSPClient, Transport } from "@codemirror/lsp-client";
import type { WorkerReply } from "./worker";

/** A transport over one worker, which reports when its module traps. */
class WorkerTransport implements Transport {
  private readonly handlers = new Set<(value: string) => void>();
  readonly worker: Worker;

  constructor(onCrash: (error: string) => void) {
    this.worker = new Worker(new URL("./worker.ts", import.meta.url), { type: "module" });
    this.worker.addEventListener("message", (event: MessageEvent<WorkerReply>) => {
      const reply = event.data;
      if (reply.kind === "crash") onCrash(reply.error);
      else for (const handler of this.handlers) handler(reply.text);
    });
    this.worker.addEventListener("error", (event) => onCrash(event.message));
  }

  send(message: string) {
    this.worker.postMessage(message);
  }
  subscribe(handler: (value: string) => void) {
    this.handlers.add(handler);
  }
  unsubscribe(handler: (value: string) => void) {
    this.handlers.delete(handler);
  }
}

/**
 * Connects `client` to a language server worker, replacing the worker when it
 * traps. Reconnecting re-runs `initialize`, and the client then reopens every
 * open document, so the new server sees the current text.
 */
export function connectWorker(client: LSPClient, onRestart: (error: string) => void) {
  let current: WorkerTransport;
  const start = () => {
    current = new WorkerTransport((error) => {
      current.worker.terminate();
      client.disconnect();
      onRestart(error);
      start();
    });
    client.connect(current);
  };
  start();
}

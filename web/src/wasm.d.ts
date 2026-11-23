// Types for the wasm-bindgen glue generated into src/wasm by `pnpm wasm`.
declare module "*/wasm/compose_wasm.js" {
  export default function init(input?: { module_or_path?: unknown }): Promise<unknown>;
  export class LanguageServer {
    constructor();
    handle(message: string): string;
    exited(): boolean;
    free(): void;
  }
  export function highlight(text: string): string;
}

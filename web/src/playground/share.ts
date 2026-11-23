// Share links that carry the program in the URL fragment.
//
// Browsers never send the fragment to the server, so shared code is not stored
// anywhere. The `v1:` prefix leaves room for other encodings later, such as
// stored snippets.

import { compressToEncodedURIComponent, decompressFromEncodedURIComponent } from "lz-string";

const PREFIX = "#v1:";

/** Returns the program encoded in `hash`, if it holds one. */
export function readShared(hash: string): string | null {
  if (!hash.startsWith(PREFIX)) return null;
  return decompressFromEncodedURIComponent(hash.slice(PREFIX.length)) || null;
}

/** Returns a URL for `href` whose fragment opens `source`. */
export function shareUrl(source: string, href: string): string {
  const url = new URL(href);
  url.hash = PREFIX + compressToEncodedURIComponent(source);
  return url.href;
}

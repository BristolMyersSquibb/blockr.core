// The browser's download, played by a test, as `download()` of
// `@blockr/core/util` starts it: a click of a link whose URL names a file.
// From then on, a click of a link starts no download of the browser's, until
// the test restores Vitest's mocks.

import { vi } from "vitest";

// A download that the browser started.
export interface Started {
  // The link that was clicked.
  readonly link: HTMLAnchorElement;
  // Whether the link was on the page as it was clicked.
  readonly connected: boolean;
  // The file that the link's URL names, if any.
  readonly blob: Blob | undefined;
}

// The downloads that the browser starts, in the order they start, and the
// URLs of the files that were revoked.
export function downloads(): { started: readonly Started[]; revoked: readonly string[] } {
  const started: Started[] = [];
  const blobs = new Map<string, Blob>();
  const revoked: string[] = [];
  vi.spyOn(URL, "createObjectURL").mockImplementation((blob) => {
    const url = `blob:${String(blobs.size + 1)}`;
    blobs.set(url, blob as Blob);
    return url;
  });
  vi.spyOn(URL, "revokeObjectURL").mockImplementation((url) => {
    revoked.push(url);
  });
  vi.spyOn(HTMLAnchorElement.prototype, "click").mockImplementation(function (this: HTMLAnchorElement) {
    started.push({ link: this, connected: this.isConnected, blob: blobs.get(this.href) });
  });
  return { started, revoked };
}

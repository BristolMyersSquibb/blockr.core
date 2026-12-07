// The two general helpers that move a file between the page and the
// user's disk, `download()` and `pickFile()`, with the browser's download and
// file picker played by the test.
// They need a page, while ./index.test.ts tests the other general helpers
// without one.

import { afterEach, describe, expect, test, vi } from "vitest";
import { picking } from "@blockr/ui/stubs";
import { downloads } from "../testing/downloads.ts";
import { download, pickFile } from "./index.ts";

afterEach(() => {
  vi.useRealTimers();
  vi.restoreAllMocks();
});

describe("download()", () => {
  test("has the browser download the text as a JSON file of the name given, through a hidden link that it then removes", async () => {
    const { started } = downloads();

    download('{"a":1}', "board.json");

    expect(started).toHaveLength(1);
    expect(started[0]?.link.download).toBe("board.json");
    expect(started[0]?.link.hidden).toBe(true);
    // The link was on the page as it was clicked, and is gone since.
    expect(started[0]?.connected).toBe(true);
    expect(started[0]?.link.isConnected).toBe(false);
    expect(started[0]?.blob?.type).toBe("application/json");
    expect(await started[0]?.blob?.text()).toBe('{"a":1}');
  });

  test("has the browser download a Blob as it is, of the name given", () => {
    const { started } = downloads();
    const zip = new Blob([new Uint8Array([1, 2, 3])], { type: "application/zip" });

    download(zip, "workflows.zip");

    expect(started).toHaveLength(1);
    expect(started[0]?.link.download).toBe("workflows.zip");
    expect(started[0]?.blob).toBe(zip);
  });

  test("revokes the URL of the file once the download has started", () => {
    vi.useFakeTimers();
    const { started, revoked } = downloads();

    download("{}", "board.json");
    expect(revoked).toEqual([]);

    vi.runAllTimers();
    expect(revoked).toEqual([started[0]?.link.href]);
  });

  test("adds its link to the document given", () => {
    const { started } = downloads();
    const doc = document.implementation.createHTMLDocument();

    download("{}", "board.json", doc);

    expect(started[0]?.link.ownerDocument).toBe(doc);
  });
});

describe("pickFile()", () => {
  test("asks the user for a JSON file, resolves with its text, and leaves no picker on the page", async () => {
    const clicked = picking(new File(['{"a":1}'], "board.json", { type: "application/json" }));

    await expect(pickFile()).resolves.toBe('{"a":1}');

    expect(clicked).toEqual([{ accept: ".json,application/json", connected: true }]);
    expect(document.querySelectorAll('input[type="file"]')).toHaveLength(0);
  });

  test("resolves with null where the user picks none, as the picker is cancelled or changes with no file", async () => {
    picking(undefined);
    await expect(pickFile()).resolves.toBeNull();
    expect(document.querySelectorAll('input[type="file"]')).toHaveLength(0);

    vi.restoreAllMocks();
    vi.spyOn(HTMLInputElement.prototype, "click").mockImplementation(function (this: HTMLInputElement) {
      this.dispatchEvent(new Event("change"));
    });
    await expect(pickFile()).resolves.toBeNull();
    expect(document.querySelectorAll('input[type="file"]')).toHaveLength(0);
  });

  test("rejects where the browser cannot read the file that the user picks", async () => {
    const file = new File(["{}"], "board.json");
    file.text = () => Promise.reject(new Error("The file could not be read."));
    picking(file);

    await expect(pickFile()).rejects.toThrow("The file could not be read.");
    expect(document.querySelectorAll('input[type="file"]')).toHaveLength(0);
  });

  test("adds its picker to the document given", async () => {
    const doc = document.implementation.createHTMLDocument();
    const owners: Document[] = [];
    vi.spyOn(HTMLInputElement.prototype, "click").mockImplementation(function (this: HTMLInputElement) {
      owners.push(this.ownerDocument);
      this.dispatchEvent(new Event("cancel"));
    });

    await expect(pickFile(doc)).resolves.toBeNull();

    expect(owners).toEqual([doc]);
  });
});

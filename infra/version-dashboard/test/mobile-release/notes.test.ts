import { describe, expect, it } from "vitest";
import { notesFiles, notesFrom } from "../../src/mobile-release/notes.js";

describe("notesFiles", () => {
  it("keys the trimmed text by locale, without the .txt suffix", () => {
    const files = notesFiles("/notes", new Map([["pl.txt", "  Nowe.\n"], ["en-US.txt", "New."]]));
    expect([...files]).toEqual([["pl", "Nowe."], ["en-US", "New."]]);
    expect(notesFrom(files)("pl-PL")).toBe("Nowe.");
  });

  it("refuses an empty file, naming it", () => {
    expect(() => notesFiles("/notes", new Map([["de.txt", " \n"]]))).toThrow("/notes/de.txt is empty");
  });
});

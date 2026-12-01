/**
 * "What's new" text for both stores.
 *
 * The App Store refuses to submit a version with an empty whatsNew once any version of the app
 * has been released, and Play shows its release notes on the listing. Neither is kept in the repo,
 * so a release either brings its own (--notes-dir, one `<locale>.txt` per store locale or per
 * language: `pl.txt` covers Play's pl-PL and the App Store's pl) or ships the generic line below.
 */
import { join } from "node:path";
import { readTextFilesEnding } from "../host/files.js";

const GENERIC: Readonly<Record<string, string>> = {
  pl: "Poprawki błędów i ulepszenia.",
  en: "Bug fixes and improvements.",
  de: "Fehlerbehebungen und Verbesserungen.",
  es: "Corrección de errores y mejoras.",
};

export { PLAY_NOTES_LIMIT } from "../mobile/model.js";

export type Notes = (locale: string) => string;

const language = (locale: string) => locale.split(/[-_]/)[0]?.toLowerCase() ?? locale;

/** Notes per locale: the exact locale's file, else its language's, else the generic line. */
export function notesFrom(files: ReadonlyMap<string, string>): Notes {
  return (locale) => files.get(locale) ?? files.get(language(locale)) ?? GENERIC[language(locale)] ?? (GENERIC["en"] as string);
}

/** Notes per locale out of `<locale>.txt` files' text, trimmed; an empty file is refused rather than shipped blank. */
export function notesFiles(dir: string, texts: ReadonlyMap<string, string>): Map<string, string> {
  const files = new Map<string, string>();
  for (const [name, raw] of texts) {
    const text = raw.trim();
    if (!text) throw new Error(`${join(dir, name)} is empty`);
    files.set(name.slice(0, -".txt".length), text);
  }
  return files;
}

/** The notes directory `dir`: read once, then decided by `notesFiles`. */
export async function readNotesDir(dir: string): Promise<Map<string, string>> {
  return notesFiles(dir, await readTextFilesEnding(dir, ".txt"));
}

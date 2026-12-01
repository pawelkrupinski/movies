/**
 * The dashboard's own source tree, read and watched in ONE place: the design rules table names this module as the
 * adapter for files, so the deploy logic receives a reader and a watcher and a test passes its own.
 */
import { existsSync, readFileSync, watch } from "node:fs";
import { copyFile, mkdir, open, readdir, readFile, unlink } from "node:fs/promises";
import { join, relative } from "node:path";

/** The text of `path`, or "" when it cannot be read. */
export function readTextOrEmpty(path: string): string {
  try {
    return readFileSync(path, "utf8");
  } catch {
    return "";
  }
}

/** Every file directly in `dir` ending in `suffix`, by name, untrimmed. */
export async function readTextFilesEnding(dir: string, suffix: string): Promise<Map<string, string>> {
  const texts = new Map<string, string>();
  for (const name of await readdir(dir)) {
    if (name.endsWith(suffix)) texts.set(name, await readFile(join(dir, name), "utf8"));
  }
  return texts;
}

/** Calls `onChange` with each changed path under `dir` (relative to it); returns how to stop watching. */
export const watchTree = (dir: string, onChange: (path: string) => void): { close(): void } =>
  watch(dir, { recursive: true }, (_event, file) => {
    if (file) onChange(relative(dir, join(dir, file.toString())));
  });

/** An append-only log file held open: ONE handle, so lines land in the order they are appended. */
export interface LogFile {
  append(line: string): Promise<void>;
  close(): Promise<void>;
}

/** The files a release works in (its worktree, build logs, lock and copied properties). */
export interface WorkFiles {
  ensureDir(path: string): Promise<void>;
  exists(path: string): boolean;
  /** Rejects when `path` cannot be read. */
  readText(path: string): Promise<string>;
  copy(from: string, to: string): Promise<void>;
  /** Removes `path`; a file already gone is no failure. */
  remove(path: string): Promise<void>;
  /** Creates `path` holding `text` unless it exists already: whether it was created. Any other failure rejects. */
  createExclusive(path: string, text: string): Promise<boolean>;
  openLog(path: string): Promise<LogFile>;
}

export const nodeFiles: WorkFiles = {
  ensureDir: async (path) => void (await mkdir(path, { recursive: true })),
  exists: (path) => existsSync(path),
  readText: (path) => readFile(path, "utf8"),
  copy: (from, to) => copyFile(from, to),
  remove: (path) => unlink(path).catch(() => {}),
  createExclusive: async (path, text) => {
    try {
      const file = await open(path, "wx");
      await file.writeFile(text);
      await file.close();
      return true;
    } catch (error) {
      if ((error as NodeJS.ErrnoException).code === "EEXIST") return false;
      throw error;
    }
  },
  openLog: async (path) => {
    const file = await open(path, "a");
    return { append: (line) => file.appendFile(`${line}\n`), close: () => file.close() };
  },
};

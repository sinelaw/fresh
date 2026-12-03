/**
 * The Node surface the unit tests use, and no more: they run under Node
 * (`run.sh`), while the plugins they test run in the editor's own runtime,
 * which has none of it. Declared here rather than taken from `@types/node`
 * so the type check needs nothing installed.
 */

declare const console: { log(...args: unknown[]): void; error(...args: unknown[]): void };

declare const process: {
  exit(code?: number): never;
  kill(pid: number, signal?: string | number): boolean;
  env: Record<string, string | undefined>;
};

declare function setTimeout(callback: (...args: unknown[]) => void, ms?: number): unknown;

declare function clearTimeout(handle: unknown): void;

interface ImportMeta {
  /** The directory of the running test file (Node 20.11+). */
  dirname: string;
}

declare module "node:fs" {
  interface Dirent {
    name: string;
    isFile(): boolean;
    isDirectory(): boolean;
  }
  export function readdirSync(path: string, options: { withFileTypes: true }): Dirent[];
  export function readdirSync(path: string): string[];
  export function readFileSync(path: string): Uint8Array;
  export function readFileSync(path: string, encoding: "utf8"): string;
  export function writeFileSync(path: string, data: string): void;
  export function mkdirSync(path: string, options?: { recursive?: boolean }): void;
  export function mkdtempSync(prefix: string): string;
  export function chmodSync(path: string, mode: number): void;
}

declare module "node:path" {
  export function dirname(path: string): string;
  export function join(...parts: string[]): string;
  export function relative(from: string, to: string): string;
  export function resolve(...parts: string[]): string;
}

declare module "node:os" {
  export function tmpdir(): string;
}

declare module "node:child_process" {
  interface ChildProcess {
    pid?: number;
    kill(signal?: string): boolean;
  }
  export function spawn(command: string, args: string[], options?: { stdio?: string }): ChildProcess;
  export function spawnSync(
    command: string,
    args: string[],
    options: { env?: Record<string, string | undefined>; encoding: "utf8" },
  ): { status: number | null; stdout: string; stderr: string };
}

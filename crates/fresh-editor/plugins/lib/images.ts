/// <reference path="./fresh.d.ts" />

/**
 * What the image viewer and Markdown compose view share about drawing an
 * image file.
 */

/** A picture placed in a buffer, as `loadImageFile` and
 * `captureProgramImage` give it. An animation is its frames' handles, the
 * first of them `handle`, shown in turn `frameMs` apart, in a loop. */
export type Picture = { handle: number; cols: number; rows: number; frames?: number[]; frameMs?: number };

/** Every handle `picture` holds: its own, or its frames'. */
export function pictureHandles(picture: Picture): number[] {
  return picture.frames ?? [picture.handle];
}

/** Image files the editor reads itself (`loadImageFile`): no program runs,
 * so they are shown whatever `editor.external_image_programs` says. A build
 * without the `image-formats` feature reads only PNG; for the others a
 * program may still draw them, where that is allowed. */
export const READ_IN_PROCESS = new Set(["png", "jpg", "jpeg", "gif", "webp", "bmp"]);

/** The editor's switch for drawing images with external programs
 * (Settings → Editor → Display, `editor.external_image_programs`; off by
 * default). Off: no program runs. */
export function externalImageProgramsOn(): boolean {
  return getEditor().getConfig()?.editor?.external_image_programs === true;
}

/** A program's `args` with `{file}`, `{width}` and `{height}` filled in. */
export function fillArgs(args: string[], file: string, width: number, height: number): string[] {
  const values: Record<string, string> = { file, width: String(width), height: String(height) };
  return args.map((a) => a.replace(/\{(file|width|height)\}/g, (_m, name: string) => values[name]));
}

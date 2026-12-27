import { dirname } from "node:path";
import { resolveGitRepoForPath } from "../lib/git_repo.ts";

// /work is mounted at /work/app. The repo is a subproject, so neither the
// workspace nor Git's container path is the right cwd for the next call.
const editor = {
  getCwd: () => "/work",
  getAuthorityLabel: () => "Container:abc",
  pathDirname: dirname,
  runOnTarget: async (_cmd: string, args: string[]) => ({
    code: 0,
    stdout: args.includes("--show-cdup") ? "../\n/work/app/src\n" : "/work/app/src\n",
  }),
} as unknown as EditorAPI;

const repo = await resolveGitRepoForPath(editor, "/work/src/lib/note.txt");
if (repo?.root !== "/work/src") throw new Error(`Expected /work/src, got ${repo?.root}`);

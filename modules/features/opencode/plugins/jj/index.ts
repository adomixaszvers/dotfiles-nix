import { execFile } from "node:child_process";
import {
  existsSync,
  lstatSync,
  readFileSync,
  readdirSync,
  realpathSync,
  writeFileSync,
} from "node:fs";
import path from "node:path";
import { promisify } from "node:util";
import { Plugin, Worktree } from "@opencode/plugin";

const exec = promisify(execFile);

const WORKSPACE_TEMPLATE =
  'json({"name" => self.name(), "root" => self.root(), "current" => self.current_workspace()}) ++ "\\n"';
const CHANGE_TEMPLATE =
  'json({"change" => self.change_id().short(), "commit" => self.commit_id().short(), "description" => self.description().first_line(), "empty" => self.empty(), "conflict" => self.conflict(), "parents" => self.parents().map(|p| p.commit_id().short())}) ++ "\\n"';
const DIFF_ENTRY_TEMPLATE =
  'json({"path" => path.display(), "status" => self.status()}) ++ "\\n"';

type Workspace = {
  name: string;
  root: string | null;
  current: boolean;
};

type ChangeState = {
  change: string;
  commit: string;
  description: string;
  empty: boolean;
  conflict: boolean;
  parents: string[];
};

type Marker = {
  version: 1;
  name: string;
  originRoot: string;
  initial: ChangeState;
  colocated: true;
};

type DiffRow = {
  file: string;
  status: "added" | "deleted" | "modified";
  additions: number;
  deletions: number;
  patch: string;
};

const MUTATING_TIMEOUT = 120_000;

async function runJj(
  bin: string,
  cwd: string,
  args: readonly string[],
  signal?: AbortSignal,
  timeout = 10_000,
): Promise<string> {
  const { stdout } = await exec(bin, ["--no-pager", "--color=never", ...args], {
    cwd,
    signal,
    timeout,
    maxBuffer: 64 * 1024 * 1024,
  });
  return stdout;
}

function jsonLines<T>(out: string): T[] {
  return out
    .split("\n")
    .filter(Boolean)
    .map((line) => JSON.parse(line) as T);
}

function safeRealpath(dir: string): string {
  try {
    return realpathSync(dir);
  } catch {
    return path.resolve(dir);
  }
}

function findJjRoot(dir: string): string | null {
  let current = path.resolve(dir);
  while (true) {
    if (existsSync(path.join(current, ".jj"))) return safeRealpath(current);
    const parent = path.dirname(current);
    if (parent === current) return null;
    current = parent;
  }
}

function canonicalRoot(dir: string): string {
  const jjDir = path.join(dir, ".jj");
  const pointer = path.join(jjDir, "repo");
  if (existsSync(pointer) && lstatSync(pointer).isFile()) {
    const repo = path.resolve(jjDir, readFileSync(pointer, "utf8").trim());
    return safeRealpath(path.dirname(path.dirname(repo)));
  }
  return safeRealpath(dir);
}

function isInside(child: string, parent: string): boolean {
  const relative = path.relative(parent, child);
  return (
    relative === "" ||
    (!relative.startsWith("..") && !path.isAbsolute(relative))
  );
}

async function workspaces(
  bin: string,
  cwd: string,
  signal?: AbortSignal,
): Promise<Workspace[]> {
  return jsonLines<Workspace>(
    await runJj(
      bin,
      cwd,
      ["--ignore-working-copy", "workspace", "list", "-T", WORKSPACE_TEMPLATE],
      signal,
    ),
  );
}

async function changeState(
  bin: string,
  cwd: string,
  signal?: AbortSignal,
  ignoreWorkingCopy = true,
): Promise<ChangeState> {
  const global = ignoreWorkingCopy ? ["--ignore-working-copy"] : [];
  const rows = jsonLines<ChangeState>(
    await runJj(
      bin,
      cwd,
      [...global, "log", "--no-graph", "-r", "@", "-T", CHANGE_TEMPLATE],
      signal,
    ),
  );
  return rows[0];
}

function markerPath(dir: string): string {
  return path.join(dir, ".jj", "opencode-workspace.json");
}

function readMarker(
  dir: string,
  name: string,
  originRoot: string,
): Marker | null {
  try {
    const marker = JSON.parse(readFileSync(markerPath(dir), "utf8")) as Marker;
    if (
      marker.version === 1 &&
      marker.name === name &&
      marker.originRoot === originRoot &&
      marker.colocated === true
    ) {
      return marker;
    }
  } catch {
    return null;
  }
  return null;
}

function workspaceName(
  directory: string,
  existing: readonly Workspace[],
): string {
  const base =
    path
      .basename(path.resolve(directory))
      .replace(/[^A-Za-z0-9._-]+/g, "-")
      .replace(/^[-.]+|[-.]+$/g, "") || "opencode";
  const names = new Set(existing.map((item) => item.name));
  if (!names.has(base)) return base;
  let suffix = 2;
  while (names.has(`${base}-${suffix}`)) suffix++;
  return `${base}-${suffix}`;
}

function diffArgs(
  mode: "working" | "branch" | "committed",
  base?: string,
): string[] {
  if (mode === "working") return ["-r", "@"];
  return [
    "--from",
    base || "trunk()",
    "--to",
    mode === "committed" ? "@-" : "@",
  ];
}

function countPatch(patch: string): { additions: number; deletions: number } {
  let additions = 0;
  let deletions = 0;
  let inHunk = false;
  for (const line of patch.split("\n")) {
    if (line.startsWith("@@ ")) {
      inHunk = true;
      continue;
    }
    if (
      line.startsWith("diff --git ") ||
      line.startsWith("index ") ||
      line.startsWith("new file ") ||
      line.startsWith("deleted file ") ||
      line.startsWith("old mode ") ||
      line.startsWith("new mode ") ||
      line.startsWith("rename ") ||
      line.startsWith("copy ")
    ) {
      inHunk = false;
      continue;
    }
    if (!inHunk) continue;
    if (line.startsWith("+")) additions++;
    else if (line.startsWith("-")) deletions++;
  }
  return { additions, deletions };
}

function splitGitPatch(patch: string): string[] {
  const starts = [...patch.matchAll(/(?:^|\n)diff --git /g)].map((match) =>
    match[0].startsWith("\n") ? match.index + 1 : match.index,
  );
  return starts.map((start, index) =>
    patch.slice(start, starts[index + 1] ?? patch.length),
  );
}

async function collectDiff(
  bin: string,
  cwd: string,
  args: readonly string[],
  context: number,
  maxBytes: number,
  signal?: AbortSignal,
): Promise<DiffRow[]> {
  const global = ["--ignore-working-copy"];
  const entries = jsonLines<{ path: string; status: string }>(
    await runJj(
      bin,
      cwd,
      [...global, "diff", ...args, "-T", DIFF_ENTRY_TEMPLATE],
      signal,
    ),
  );
  if (entries.length === 0) return [];
  const statuses = entries.map((entry) =>
    entry.status === "added"
      ? "added"
      : entry.status === "removed" || entry.status === "deleted"
        ? "deleted"
        : "modified",
  ) as DiffRow["status"][];
  const combined = await runJj(
    bin,
    cwd,
    [...global, "diff", ...args, "--git", "--context", String(context)],
    signal,
  ).catch((error: unknown) =>
    error instanceof Error &&
    "code" in error &&
    error.code === "ERR_CHILD_PROCESS_STDIO_MAXBUFFER"
      ? ""
      : Promise.reject(error),
  );
  const chunks = splitGitPatch(combined);
  const patches =
    chunks.length === entries.length
      ? chunks
      : await Promise.all(
          entries.map((entry) =>
            runJj(
              bin,
              cwd,
              [
                ...global,
                "diff",
                ...args,
                "--git",
                "--context",
                String(context),
                "--",
                `root:${JSON.stringify(entry.path)}`,
              ],
              signal,
            ).catch((error: unknown) =>
              error instanceof Error &&
              "code" in error &&
              error.code === "ERR_CHILD_PROCESS_STDIO_MAXBUFFER"
                ? ""
                : Promise.reject(error),
            ),
          ),
        );
  const rows: DiffRow[] = [];
  let total = 0;
  for (let index = 0; index < entries.length; index++) {
    const patch = patches[index];
    const { additions, deletions } = countPatch(patch);
    const pooled = total + Buffer.byteLength(patch);
    rows.push({
      file: entries[index].path,
      status: statuses[index],
      additions,
      deletions,
      patch:
        pooled > maxBytes || !patch
          ? `diff --git a/${entries[index].path} b/${entries[index].path}\n`
          : patch,
    });
    total = pooled;
  }
  return rows;
}

async function trackedFiles(
  bin: string,
  cwd: string,
  signal?: AbortSignal,
): Promise<Set<string>> {
  const out = await runJj(
    bin,
    cwd,
    [
      "--ignore-working-copy",
      "file",
      "list",
      "-r",
      "@",
      "-T",
      'json(path) ++ "\\n"',
    ],
    signal,
  );
  return new Set(jsonLines<string>(out));
}

function hasExtraFiles(dir: string, tracked: ReadonlySet<string>): boolean {
  const stack = [dir];
  while (stack.length > 0) {
    const current = stack.pop()!;
    let entries: ReturnType<typeof readdirSync>;
    try {
      entries = readdirSync(current, { withFileTypes: true });
    } catch {
      return true;
    }
    for (const entry of entries) {
      if (entry.name === ".jj" || entry.name === ".git") continue;
      const absolute = path.join(current, entry.name);
      if (entry.isSymbolicLink() || entry.isFile()) {
        if (!tracked.has(path.relative(dir, absolute))) return true;
      } else if (entry.isDirectory()) {
        stack.push(absolute);
      }
    }
  }
  return false;
}

async function busySession(
  ctx: Plugin.Context,
  directory: string,
  signal: AbortSignal,
): Promise<boolean> {
  let cursor: string | undefined;
  do {
    const page = await ctx.session.list(
      cursor
        ? { cursor, limit: 100 }
        : { project: ctx.location.project.id, limit: 100 },
      { signal },
    );
    for (const session of page.data) {
      signal.throwIfAborted();
      if ((session.time.busy ?? 0) <= (session.time.idle ?? 0)) continue;
      if (isInside(session.location.directory, directory)) return true;
    }
    cursor = page.cursor.next ?? undefined;
  } while (cursor);
  return false;
}

function sameState(a: ChangeState, b: ChangeState): boolean {
  return (
    a.change === b.change &&
    a.commit === b.commit &&
    a.description === b.description &&
    a.empty === b.empty &&
    a.conflict === b.conflict &&
    a.parents.length === b.parents.length &&
    a.parents.every((parent, index) => parent === b.parents[index])
  );
}

export default Plugin.define({
  id: "jj",
  async setup(ctx) {
    const bin = String(ctx.options.jj ?? "jj");
    const canonical = ctx.location.project.canonical;
    const canonicalJj = findJjRoot(canonical);
    if (!findJjRoot(ctx.location.directory) && !canonicalJj) return;

    if (findJjRoot(ctx.location.directory)) {
      await ctx.vcs.transform((editor) => {
        editor.add({
          id: "jj",
          name: "Jujutsu",
          info: async (scope, context) => {
            const root =
              findJjRoot(scope.directory) ??
              findJjRoot(scope.worktree) ??
              findJjRoot(scope.canonical);
            if (!root) return { branch: {} };
            const out = await runJj(
              bin,
              root,
              [
                "--ignore-working-copy",
                "log",
                "--no-graph",
                "-n",
                "1",
                "-r",
                "@",
                "-T",
                'json(self.local_bookmarks().map(|b| b.name())) ++ "\\n"',
              ],
              context.signal,
            );
            const bookmarks = jsonLines<string[]>(out)[0] ?? [];
            return { branch: { current: bookmarks[0] } };
          },
          base: async () => ({
            name: "trunk()",
            ref: "trunk()",
            source: "default",
          }),
          branches: async (scope, context) => {
            const root =
              findJjRoot(scope.directory) ??
              findJjRoot(scope.worktree) ??
              findJjRoot(scope.canonical);
            if (!root) return [];
            const out = await runJj(
              bin,
              root,
              [
                "--ignore-working-copy",
                "bookmark",
                "list",
                "-T",
                'json(self.name()) ++ "\\n"',
              ],
              context.signal,
            );
            const names = [...new Set(jsonLines<string>(out))];
            return (
              scope.search
                ? names.filter((name) =>
                    name.toLowerCase().includes(scope.search!.toLowerCase()),
                  )
                : names
            ).slice(0, scope.limit);
          },
          status: async (scope, context) => {
            const root =
              findJjRoot(scope.directory) ??
              findJjRoot(scope.worktree) ??
              findJjRoot(scope.canonical);
            if (!root) return [];
            const rows = await collectDiff(
              bin,
              root,
              ["-r", "@"],
              0,
              0,
              context.signal,
            );
            return rows.map(({ file, status, additions, deletions }) => ({
              file,
              status,
              additions,
              deletions,
            }));
          },
          diff: async (scope, context) => {
            const root =
              findJjRoot(scope.directory) ??
              findJjRoot(scope.worktree) ??
              findJjRoot(scope.canonical);
            if (!root) return [];
            return collectDiff(
              bin,
              root,
              diffArgs(scope.mode, scope.base),
              scope.context,
              scope.maxOutputBytes,
              context.signal,
            );
          },
        });
        editor.default.set("jj");
      });

      await ctx.session.hook("prompt", async (event) => {
        try {
          const session = await ctx.session.get({ sessionID: event.sessionID });
          const root = findJjRoot(session.location.directory);
          if (!root) {
            await ctx.session.instructions.entry.remove({
              sessionID: event.sessionID,
              key: "jj",
            });
            return;
          }
          const state = await changeState(bin, session.location.directory);
          const all = await workspaces(bin, root);
          const siblings = all
            .filter((item) => !item.current)
            .map((item) => item.name);
          const lines = [
            `jj @ ${state.change} ${state.description || "(no description)"}`,
            `conflict: ${state.conflict ? "yes" : "no"}`,
          ];
          if (siblings.length > 0) {
            lines.push(`other workspaces: ${siblings.join(", ")}`);
            lines.push(
              "shared op log and mutable parents: check `jj log -r '(@-:: & working_copies()) ~ @'` before rewriting or undoing",
            );
          }
          await ctx.session.instructions.entry.put({
            sessionID: event.sessionID,
            key: "jj",
            value: `jj working copy at the last user message (your own jj commands since may have moved @):\n${lines.join("\n")}`,
          });
        } catch (error) {
          console.error("jj plugin: prompt hook failed", error);
        }
      });
    }

    if (canonicalJj) {
      await ctx.worktree.transform((editor) => {
        editor.add({
          id: "jj",
          async create(input, { signal }) {
            const root = findJjRoot(input.sourceDirectory);
            if (!root)
              throw new Error("Source directory is not a Jujutsu repository");
            const originRoot = canonicalRoot(root);
            if (!existsSync(path.join(root, ".git"))) {
              throw new Error(
                "OpenCode jj workspaces require a colocated repository (.jj/ alongside .git/)",
              );
            }
            const name = workspaceName(
              input.directory,
              await workspaces(bin, root, signal),
            );
            const args = ["workspace", "add", "--name", name, "--colocate"];
            if (input.branch) args.push("-r", input.branch);
            args.push("--", input.directory);
            await runJj(bin, root, args, signal, MUTATING_TIMEOUT);
            try {
              const initial = await changeState(bin, input.directory, signal);
              const marker: Marker = {
                version: 1,
                name,
                originRoot,
                initial,
                colocated: true,
              };
              writeFileSync(
                markerPath(input.directory),
                `${JSON.stringify(marker, null, 2)}\n`,
                {
                  flag: "wx",
                },
              );
            } catch (error) {
              const cleanup = existsSync(input.directory) ? "remove" : "forget";
              await runJj(
                bin,
                originRoot,
                ["workspace", cleanup, name],
                signal,
                MUTATING_TIMEOUT,
              ).catch(() => {});
              throw error;
            }
            return { directory: input.directory };
          },
          async remove(input, { signal }) {
            const existing = (() => {
              try {
                return lstatSync(input.directory);
              } catch {
                return null;
              }
            })();
            if (
              existing &&
              (existing.isSymbolicLink() || !existing.isDirectory())
            ) {
              throw new Error(
                `Refusing to remove non-directory ${input.directory}`,
              );
            }
            const localRoot = existing ? findJjRoot(input.directory) : null;
            const root = localRoot ?? findJjRoot(canonical);
            if (!root)
              throw new Error(`No Jujutsu repository for ${input.directory}`);
            const originRoot = canonicalRoot(root);
            const entries = await workspaces(bin, root, signal);
            const target = entries.find((item) => {
              if (!item.root) return false;
              try {
                return (
                  realpathSync(item.root) === realpathSync(input.directory)
                );
              } catch {
                return (
                  path.resolve(item.root) === path.resolve(input.directory)
                );
              }
            });
            if (!target?.name || !target.root || target.name === "default") {
              throw new Error(
                `${input.directory} is not a removable jj workspace`,
              );
            }
            const marker = existing
              ? readMarker(target.root, target.name, originRoot)
              : null;
            if (existing && !marker) {
              throw new Error(
                `${input.directory} is not an OpenCode-managed jj workspace`,
              );
            }
            if (await busySession(ctx, target.root, signal)) {
              throw new Error(
                "A running OpenCode session is using this jj workspace. Stop or move it before removing the workspace.",
              );
            }
            if (!input.force && existing && marker) {
              const current = await changeState(
                bin,
                target.root,
                signal,
                false,
              );
              if (!sameState(current, marker.initial)) {
                throw new Worktree.OperationError({
                  message: "Working copy or history changed",
                  forceRequired: true,
                });
              }
              const tracked = await trackedFiles(bin, target.root, signal);
              if (hasExtraFiles(target.root, tracked)) {
                throw new Worktree.OperationError({
                  message: "Workspace contains ignored or untracked files",
                  forceRequired: true,
                });
              }
            }
            const operation = existing ? "remove" : "forget";
            await runJj(
              bin,
              originRoot,
              ["workspace", operation, target.name],
              signal,
              MUTATING_TIMEOUT,
            );
          },
          async list(sourceDirectory, { signal }) {
            const root = findJjRoot(sourceDirectory);
            if (!root) return [];
            const originRoot = canonicalRoot(root);
            const entries = await workspaces(bin, root, signal);
            const result: { directory: string; type: "root" | "worktree" }[] =
              [];
            for (const entry of entries) {
              const directory =
                entry.root ?? (entry.name === "default" ? originRoot : null);
              if (!directory) continue;
              const normalized = safeRealpath(directory);
              if (normalized === originRoot) {
                result.push({ directory: originRoot, type: "root" });
              } else if (readMarker(normalized, entry.name, originRoot)) {
                result.push({ directory: normalized, type: "worktree" });
              }
            }
            return result;
          },
        });
      });
    }
  },
});

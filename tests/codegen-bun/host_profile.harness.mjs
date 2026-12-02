// SPDX-License-Identifier: MPL-2.0
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import * as subject from "./host_profile.bun.js";

const root = mkdtempSync(join(tmpdir(), "affinescript-bun-esm-"));
const nested = join(root, "nested");
const file = join(nested, "probe.txt");

try {
  subject.make_directory(nested);
  if (!subject.is_directory(nested)) throw new Error("mkdir/stat directory failed");
  subject.write_text(file, "Bun host profile");
  if (!subject.is_file(file)) throw new Error("write/stat file failed");
  if (subject.read_text(file) !== "Bun host profile") throw new Error("text round trip failed");
  if (subject.file_size(file) !== 16) throw new Error("file size failed");
  if (subject.first_byte(file) !== 66) throw new Error("byte read failed");
  if (subject.argument_count() !== 2) throw new Error("argv lowering failed");
  if (subject.environment_value("AFFINESCRIPT_BUN_PROBE") !== "estate") {
    throw new Error("environment lowering failed");
  }
  if (subject.environment_value("AFFINESCRIPT_BUN_MISSING") !== "") {
    throw new Error("missing environment value failed");
  }
  if (subject.run_successful_child() !== 0) throw new Error("subprocess lowering failed");
  // Captured run (bun_run_capture): planted controls with known answers.
  const captured = subject.run_captured("echo hi; echo err >&2; exit 3", "");
  if (captured.status !== 3) throw new Error(`capture status failed: ${captured.status}`);
  if (captured.stdout !== "hi\n") throw new Error(`capture stdout failed: ${JSON.stringify(captured.stdout)}`);
  if (captured.stderr !== "err\n") throw new Error(`capture stderr failed: ${JSON.stringify(captured.stderr)}`);
  const inDir = subject.run_captured("pwd", nested);
  if (inDir.status !== 0 || inDir.stdout.trim() !== nested) {
    throw new Error(`capture cwd failed: ${JSON.stringify(inDir)}`);
  }
  const missing = subject.run_missing_program();
  if (missing.status !== 1 || !missing.stderr.includes("affinescript-no-such-program")) {
    throw new Error(`capture spawn-error failed: ${JSON.stringify(missing)}`);
  }
  const empty = subject.run_empty_command();
  if (empty.status !== 1 || empty.stderr === "") {
    throw new Error(`capture empty-command failed: ${JSON.stringify(empty)}`);
  }
  subject.remove_path(file);
  let missingPathThrew = false;
  try {
    subject.is_file(file);
  } catch (error) {
    if (error?.code !== "ENOENT") throw error;
    missingPathThrew = true;
  }
  if (!missingPathThrew) throw new Error("remove did not make path absent");
  // pathExists is the total check: false for the removed file, never a throw.
  if (subject.exists(file) !== false) throw new Error("pathExists on a missing path is not false");
  if (subject.exists(nested) !== true) throw new Error("pathExists on a directory is not true");
  // tryWriteTextFile / tryRenamePath are total: false on a host error, never a throw.
  const staged = join(nested, "staged.tmp");
  const published = join(nested, "published.txt");
  if (subject.try_write(staged, "v1") !== true) throw new Error("tryWriteTextFile failed on a writable path");
  if (subject.try_write(join(root, "no-such-dir", "x"), "v") !== false) throw new Error("tryWriteTextFile into a missing directory is not false");
  if (subject.try_write(published, "old") !== true) throw new Error("tryWriteTextFile could not create the target");
  if (subject.try_rename(staged, published) !== true) throw new Error("tryRenamePath failed");
  if (subject.read_text(published) !== "v1") throw new Error("tryRenamePath did not replace the target");
  if (subject.exists(staged) !== false) throw new Error("tryRenamePath left the source behind");
  if (subject.try_rename(staged, published) !== false) throw new Error("tryRenamePath of a missing source is not false");
} finally {
  rmSync(root, { recursive: true, force: true });
}

const moduleUrl = new URL("./host_profile.bun.js", import.meta.url).href;
const stdinProbe = Bun.spawnSync({
  cmd: ["bun", "-e", `const m = await import(${JSON.stringify(moduleUrl)}); process.stdout.write(m.read_standard_input());`],
  stdin: new TextEncoder().encode("stdin-probe"),
  stdout: "pipe",
  stderr: "pipe",
});
if (stdinProbe.exitCode !== 0 || stdinProbe.stdout.toString() !== "stdin-probe") {
  throw new Error(`stdin lowering failed: ${stdinProbe.stderr.toString()}`);
}

const exitProbe = Bun.spawnSync({
  cmd: ["bun", "-e", `const m = await import(${JSON.stringify(moduleUrl)}); m.exit_with(23);`],
  stdout: "pipe",
  stderr: "pipe",
});
if (exitProbe.exitCode !== 23) throw new Error("exit-status lowering failed");

console.log("Bun-ESM host profile: ok");

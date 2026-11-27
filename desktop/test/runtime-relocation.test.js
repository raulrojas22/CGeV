const assert = require("node:assert/strict");
const { spawnSync } = require("node:child_process");
const fs = require("node:fs");
const os = require("node:os");
const path = require("node:path");
const test = require("node:test");
const { quoteRelocatedRWrapperPaths } = require("../src/runtime-relocation");

test("relocated R wrappers run bundled sed from a path with spaces", { skip: process.platform === "win32" }, (t) => {
  const tempRoot = fs.mkdtempSync(path.join(os.tmpdir(), "cgv-runtime-test-"));
  t.after(() => fs.rmSync(tempRoot, { recursive: true, force: true }));
  const runtimeRoot = path.join(tempRoot, "CGV Desktop $test's", "runtime");
  const rHome = path.join(runtimeRoot, "lib", "R");
  const sed = path.join(runtimeRoot, "bin", "sed");
  const wrappers = [path.join(runtimeRoot, "bin", "R"), path.join(rHome, "bin", "R")];
  const source = [
    "#!/bin/sh",
    `R_HOME_DIR=${rHome}`,
    `SED=${sed}`,
    "if test -n \"`echo ${2} | ${SED} 's/^-.*//'`\"; then",
    "  printf '%s\\n' \"$R_HOME_DIR\"",
    "  printf '%s\\n' \"$2\" | \\",
    "    $SED -e 's/foo/bar/' | ${SED} -e 's/bar/ok/'",
    "else",
    "  echo \"ERROR: option '-e' requires a non-empty argument\" >&2",
    "  exit 1",
    "fi",
    ""
  ].join("\n");

  for (const wrapper of wrappers) {
    fs.mkdirSync(path.dirname(wrapper), { recursive: true });
    fs.writeFileSync(wrapper, source);
  }
  fs.symlinkSync("/usr/bin/sed", sed);

  quoteRelocatedRWrapperPaths(runtimeRoot);
  const repaired = fs.readFileSync(wrappers[0], "utf8");
  quoteRelocatedRWrapperPaths(runtimeRoot);
  assert.equal(fs.readFileSync(wrappers[0], "utf8"), repaired);

  for (const wrapper of wrappers) {
    const result = spawnSync("/bin/sh", [wrapper, "-e", "foo"], { encoding: "utf8" });
    assert.equal(result.status, 0, result.stderr);
    assert.equal(result.stderr, "");
    assert.equal(result.stdout, `${rHome}\nok\n`);
  }
});

const fs = require("node:fs");
const path = require("node:path");

function allowPrunedFilesInCondaUnpack(unpackPath) {
  const source = fs.readFileSync(unpackPath, "utf8");
  const target = source.replace(
    /^(\s*)update_prefix\(new_path, new_prefix, placeholder, mode=mode\)$/gm,
    "$1if os.path.exists(new_path):\n$1    update_prefix(new_path, new_prefix, placeholder, mode=mode)"
  );
  if (target === source) {
    throw new Error(`Unable to prepare conda-unpack for: ${unpackPath}`);
  }
  fs.writeFileSync(unpackPath, target);
}

function quoteRelocatedRWrapperPaths(runtimeRoot) {
  for (const wrapper of ["bin/R", "lib/R/bin/R"]) {
    const wrapperPath = path.join(runtimeRoot, wrapper);
    const source = fs.readFileSync(wrapperPath, "utf8");
    if (!/^R_HOME_DIR=/m.test(source)) {
      throw new Error(`Unable to prepare R wrapper: ${wrapperPath}`);
    }

    const target = source.replace(
      /^(R_(?:HOME|SHARE|INCLUDE|DOC)_DIR|SED)=(\/[^\r\n]*)$/gm,
      (_match, name, runtimePath) => `${name}='${runtimePath.replace(/'/g, "'\\''")}'`
    ).replace(
      // In the R wrapper, SED is a command in a pipeline or on a continuation line.
      /(^[ \t]*|\|[ \t]*)\$(?:\{SED\}|SED)(?=[ \t])/gm,
      '$1"${SED}"'
    );
    if (target !== source) fs.writeFileSync(wrapperPath, target);
  }
}

module.exports = { allowPrunedFilesInCondaUnpack, quoteRelocatedRWrapperPaths };

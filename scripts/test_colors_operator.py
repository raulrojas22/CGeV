#!/usr/bin/env python3
"""Local-only exercise of the real backup commands, release selection and restore logic."""
import os
from pathlib import Path
import shlex
import subprocess
import sys
import tempfile
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "deploy"))
import colors


def shell(code, env):
    subprocess.run(["bash", "-ec", code], env=env, check=True)


def rejected(fn, *args):
    try:
        fn(*args)
    except ValueError:
        return
    raise AssertionError("operation should have been refused")


with tempfile.TemporaryDirectory(prefix="cgev-operator-test-") as tmp:
    root = Path(tmp)
    app = root / "app"
    backup_root = root / "rollback"
    for path in (backup_root, app / "shinyproxy", app / "deploy/nginx", app / "cache", root / "bin"):
        path.mkdir(parents=True)
    for name in ("docker-compose.shinyproxy.colors.yml", "shinyproxy/application.yml",
                 "deploy/nginx/cgv-shinyproxy-colors.conf", ".env.background-reports"):
        (app / name).write_text("fixture\n")
    podman = root / "bin/podman"
    podman.write_text("""#!/bin/sh
set -eu
case "$1 $2" in
    "image exists") exit 1 ;;
    "image inspect") echo "$MOCK_ID" ;;
    "save --format") printf 'image archive' > "$5" ;;
    "inspect cgv-shinyproxy") echo "CGV_IMAGE=$MOCK_TAG" ;;
    "inspect cgv-background-report-worker") echo "$MOCK_TAG" ;;
    "container exists") exit 1 ;;
    *) echo 'fixture' ;;
esac
""")
    podman.chmod(0o755)
    compose = root / "bin/podman-compose"
    compose.write_text('#!/bin/sh\nset -eu\ntest "$CGV_IMAGE" = "$MOCK_TAG"\n')
    compose.chmod(0o755)
    stamps = ["20260101T000000Z", "20260102T000000Z", "20260103T000000Z"]
    tags = ["localhost/cgv:release-" + letter * 12 + "-" + ts for letter, ts in zip("abc", stamps)]
    env = dict(os.environ, PATH=str(podman.parent) + ":" + os.environ["PATH"], REMOTE_PATH=str(root))
    sha = colors.commit("HEAD")
    rows = []
    with patch.object(colors, "APP", str(app)), patch.object(colors, "BACKUPS", str(backup_root)):
        for i in (1, 2):
            old, new, stamp = tags[i - 1], tags[i], stamps[i]
            image_id = str(i) * 64
            env.update(MOCK_ID=image_id, MOCK_TAG=old)
            (app / ".env").write_text("CGV_IMAGE=" + old + "\n")
            (app / "server.R").write_text("version " + old)
            (app / "cache/session").write_text("persistent")
            src = colors.controller(sha, root / "checkout", (old, image_id, new, stamp))
            colors.syntax(src)
            backup = backup_root / (stamp + "-cgev")
            settings = src[:src.index("usage()")]
            setup = '\ndie() { exit 1; }\nrssh() { bash -ec "$1"; }\n'
            part = colors.section(src, 'echo "[2/7]', 'echo "[3/7]')
            shell(settings + setup + "BACKUP_DIR=" + shlex.quote(str(backup)) + "\n" + part, env)
            assert (backup / "LISTO").exists() and not (backup / "source/cache").exists()
            assert (backup / "operacion").read_text().split() == [old, new]
            shell("cd " + shlex.quote(str(backup)) + " && sha256sum -c --status SHA256SUMS", env)
            rows.insert(0, (stamp, "PUBLICADA", old, new))
            (app / ".env").write_text("CGV_IMAGE=" + new + "\n")
        rejected(colors.select_return, rows, tags[2], stamps[1])
        pending = (stamps[2], "PENDIENTE", tags[1], tags[2])
        assert colors.select_return([pending, rows[1]], tags[1]) == pending
        rejected(colors.select_return, [pending], tags[0])
        restoring = (stamps[2], "RESTAURANDO", tags[1], tags[2])
        assert colors.select_return([restoring, rows[1]], tags[1]) == restoring
        for i in (2, 1):
            old, new, stamp = tags[i - 1], tags[i], stamps[i]
            assert colors.select_return(rows, new)[0] == stamp
            backup = backup_root / (stamp + "-cgev")
            recovery = (backup / "recuperar.sh").read_text()
            colors.syntax(recovery)
            # Restore real fixture files. Replace service operations only.
            assert recovery.endswith("\nrollback_release\n")
            recovery = recovery[:-len("rollback_release\n")] + """
teardown_stack_command=true
start_background_worker() { test "$1" = "$MOCK_TAG"; }
wait_for_release() { test "$1" = "$MOCK_TAG"; }
rollback_release
"""
            env["MOCK_TAG"] = old
            (app / "candidate-only.R").touch()
            (app / "cache/session").write_text("user data during deploy")
            shell(recovery, env)
            assert (app / "server.R").read_text() == "version " + old
            assert (app / ".env").read_text().strip() == "CGV_IMAGE=" + old
            assert (app / "cache/session").read_text() == "user data during deploy"
            assert (backup / "REVERTIDA").exists() and not (app / "candidate-only.R").exists()
            rows = [r if r[0] != stamp else (stamp, "REVERTIDA", old, new) for r in rows]
        rejected(colors.select_return, rows, tags[0])
print("OK: two verified backups, two successive restores, persistent cache and stale-backup rejection")

#!/usr/bin/env python3
"""Publicar un commit de CGeV en Colors y recuperar su versión anterior."""
import argparse
import contextlib
import os
from pathlib import Path
import re
import shlex
import subprocess
import sys
import tempfile

HOME_DIR = "/home/rarojas/cgv"
APP = HOME_DIR + "/app"
BACKUPS = HOME_DIR + "/rollback"
DEPLOY = "deploy/deploy-colors-shinyproxy.sh"
SSH = ["ssh", "-o", "BatchMode=yes", "-o", "ConnectTimeout=12",
       "-o", "ServerAliveInterval=15", "-o", "ServerAliveCountMax=3", "colors"]
PUBLIC = "https://cgev.mobilomics.org/"
STAMP = r"[0-9]{8}T[0-9]{6}Z"
TAG = rf"localhost/cgv:release-([0-9a-f]{{12,40}})-({STAMP})"
ROOT = Path(subprocess.check_output(
    ["git", "-C", str(Path(__file__).resolve().parent), "rev-parse", "--show-toplevel"], text=True
).strip())


def git(*args):
    return subprocess.check_output(["git", "-C", str(ROOT), *args], text=True).strip()


def commit(ref):
    return git("rev-parse", "--verify", "--end-of-options", ref + "^{commit}")


def remote(script, capture=False):
    proc = subprocess.run(SSH + ["bash -se"], input="set -euo pipefail\n" + script, text=True,
                          stdout=subprocess.PIPE if capture else None, check=True)
    return proc.stdout.strip() if capture else None


@contextlib.contextmanager
def release_lock():
    # Held on the host for the duration of the operator connection, including local tests.
    cmd = f"flock -n '{BACKUPS}/.cgev-publicacion.lock' sh -c 'echo LOCKED; cat >/dev/null'"
    with subprocess.Popen(SSH + [cmd], stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True) as lock:
        try:
            if lock.stdout.readline().strip() != "LOCKED":
                raise ValueError("No se obtuvo el bloqueo de publicación en Colors. Comprueba si hay otra operación.")
            yield
        finally:
            lock.stdin.close()


def configured():
    tag = remote(f"sed -n 's/^CGV_IMAGE=//p' '{APP}/.env'", True)
    if not re.fullmatch(TAG, tag):
        raise ValueError("La etiqueta configurada en Colors es ambigua.")
    return tag


def live():
    tag = configured()
    lines = remote(f"""podman inspect cgv-shinyproxy --format '{{{{range .Config.Env}}}}{{{{println .}}}}{{{{end}}}}' | sed -n 's/^CGV_IMAGE=//p'
podman inspect cgv-background-report-worker --format '{{{{.ImageName}}}}'
podman image inspect '{tag}' --format '{{{{.Id}}}} {{{{index .Labels "org.opencontainers.image.revision"}}}}'
""", True).splitlines()
    if len(lines) != 3 or lines[:2] != [tag, tag]:
        raise ValueError("La configuración, el proxy y el worker no coinciden.")
    image_id, revision = lines[2].split()
    image_id = image_id.split(":")[-1]
    short = re.fullmatch(TAG, tag).group(1)
    if not re.fullmatch(r"[0-9a-f]{64}", image_id) or not re.fullmatch(r"[0-9a-f]{12,40}", revision):
        raise ValueError("La imagen activa carece de identidad verificable.")
    sha = commit(revision)
    if not sha.startswith(short):
        raise ValueError("La etiqueta de la imagen difiere de su commit.")
    return tag, image_id, sha


def history():
    # Only fully backed up operations are eligible for rollback.
    raw = remote(f"""for d in '{BACKUPS}'/*-cgev; do
  test -f "$d/LISTO" || continue
  state=PENDIENTE
  if test -f "$d/REVERTIDA"; then state=REVERTIDA
  elif test -f "$d/RESTAURANDO"; then state=RESTAURANDO
  elif test -f "$d/PUBLICADA"; then state=PUBLICADA; fi
  printf '%s %s %s\n' "${{d##*/}}" "$state" "$(cat "$d/operacion")"
done""", True)
    rows = []
    for line in raw.splitlines():
        directory, state, old, new = line.split()
        stamp = directory[:-len("-cgev")]
        if (not re.fullmatch(STAMP, stamp) or directory != stamp + "-cgev" or
                not re.fullmatch(TAG, old) or not re.fullmatch(TAG, new) or
                re.fullmatch(TAG, new).group(2) != stamp):
            raise ValueError("Registro de publicación inválido en Colors.")
        rows.append((stamp, state, old, new))
    return sorted(rows, reverse=True)


def select_return(rows, active, requested=None):
    # If a build stopped after sync while the old image still serves, undo that attempt first.
    candidates = [row for row in rows if row[1] != "REVERTIDA" and
                  (row[3] == active or (row[1] in ("PENDIENTE", "RESTAURANDO") and row[2] == active))]
    if not candidates:
        raise ValueError("No hay una operación recuperable de este gestor para la imagen configurada.")
    latest = max(candidates)
    if requested and latest[0] != requested:
        raise ValueError("Ese respaldo no corresponde al paso de retorno actual: " + latest[0])
    return latest


def replace_one(text, old, new):
    if text.count(old) != 1:
        raise ValueError("Cambió el guion oficial de Colors. Revisa su integración antes de publicar.")
    return text.replace(old, new)


def section(text, start, end):
    if text.count(start) != 1 or text.count(end) != 1:
        raise ValueError("No se pudo identificar una sección del despliegue oficial.")
    return text[text.index(start):text.index(end, text.index(start))]


def protected_paths(src):
    block = section(src, '  --exclude=\'/.git\'', '  "${SCRIPT_DIR}/" "${REMOTE_TARGET}:${APP_DIR}/"')
    flags = shlex.split(block.replace("\\\n", " "))
    if (any(not flag.startswith("--exclude=/") for flag in flags) or
        not {"/.git", "/.env", "/.env.*", "/annotations", "/genomes", "/data", "/cache",
             "/go_annotations", "/ncbi_downloads", "/www/screencasts", "/shinyproxy"} <=
        {flag[len("--exclude="):] for flag in flags}):
        raise ValueError("No se pudieron validar las exclusiones de los datos persistentes.")
    return shlex.join(flags)


def controller(sha, checkout, operation=None):
    # Reuse the tests, build, staged configs, cutover, readiness and rollback from the selected release.
    src = git("show", sha + ":" + DEPLOY) + "\n"
    src = src.replace(section(src, 'DEPLOY_DIR="', 'REMOTE_TARGET="${REMOTE_TARGET'),
                      "SCRIPT_DIR=" + shlex.quote(str(checkout)) + "\n")
    src = src.replace(section(src, '[[ -f "$LOCAL_EMAIL_ENV" ]]', 'git -C "$SCRIPT_DIR" rev-parse --is-inside'), "")
    mail = """rssh "set -e
  test -s '${REMOTE_EMAIL_ENV}'
  test \\"\\$(stat -c '%a' '${REMOTE_EMAIL_ENV}')\\" = 600
  for k in FEEDBACK_RESEND_API_KEY FEEDBACK_TO_EMAIL FEEDBACK_FROM_EMAIL; do
    grep -Eq \\"^\\${k}=.+$\\" '${REMOTE_EMAIL_ENV}'
  done"
"""
    src = src.replace(section(src, "# Copy only the allow-listed mail variables.",
                              'echo "  Preparando candidatos server-owned'), mail)
    if operation is None:
        return src
    old, image_id, new, stamp = operation
    backup = BACKUPS + "/" + stamp + "-cgev"
    flags = protected_paths(src)
    restore = f"    rsync -a --checksum --delete-delay {flags} '${{BACKUP_DIR}}/source/' '${{APP_DIR}}/'\n"
    copy_env = "    cp -p '${BACKUP_DIR}/app.env' .env"
    src = replace_one(src, copy_env, restore + copy_env)
    src = replace_one(src, '  start_background_worker "$CURRENT_IMAGE" && wait_for_release "$CURRENT_IMAGE" 1\n}',
                      '  start_background_worker "$CURRENT_IMAGE" && wait_for_release "$CURRENT_IMAGE" 1 && '
                      '''rssh "touch '${BACKUP_DIR}/REVERTIDA'"\n}''')
    src = replace_one(src, 'rollback_release() {',
                      """rollback_release() {
  rssh "touch '${BACKUP_DIR}/RESTAURANDO'" || return 1""")
    # Store the exact recovery procedure alongside the archive. Later application changes cannot alter it.
    settings = section(src, 'REMOTE_TARGET="${REMOTE_TARGET', "usage()")
    functions = section(src, 'teardown_stack_command="', 'echo "[6/7]').rsplit('echo ""', 1)[0]
    recovery = ("set -eu\nSCRIPT_DIR=.\n" + settings + "\nrssh() { bash -ec \"$1\"; }\n"
                + "CURRENT_IMAGE=" + old + "\nBACKUP_DIR=" + backup + "\n" + functions + "\nrollback_release\n")
    syntax(recovery)
    guard = f"""set -eu
test "$(sed -n 's/^CGV_IMAGE=//p' '{APP}/.env')" = '{old}'
test "$(podman inspect cgv-shinyproxy --format '{{{{range .Config.Env}}}}{{{{println .}}}}{{{{end}}}}' | sed -n 's/^CGV_IMAGE=//p')" = '{old}'
test "$(podman inspect cgv-background-report-worker --format '{{{{.ImageName}}}}')" = '{old}'
test "$(podman image inspect '{old}' --format '{{{{.Id}}}}' | sed 's/^sha256://')" = '{image_id}'
"""
    snapshot = guard + f"""umask 077
if podman image exists '{new}'; then echo 'La etiqueta candidata ya existe.' >&2; exit 1; fi
mkdir -m 700 '{backup}'
cd '{backup}'
mkdir source
rsync -a {flags} '{APP}/' source/
podman save --format oci-archive -o anterior.oci '{old}'
printf '%s\n' '{old} {new}' > operacion
printf '%s\n' '{image_id}' > imagen.id
printf '%s' {shlex.quote(recovery)} > recuperar.sh
"""
    src = replace_one(src, 'BACKUP_DIR="${REMOTE_PATH}/rollback/${DEPLOY_UTC}-pre-app-deploy"', "BACKUP_DIR=" + backup)
    src = replace_one(src, """rssh "set -e
  mkdir -p '${BACKUP_DIR}'""", "rssh " + shlex.quote(snapshot) + '\nrssh "set -e')
    ready = """rssh "set -e
  cd '${BACKUP_DIR}'
  sha256sum anterior.oci operacion imagen.id recuperar.sh app.env application.yml docker-compose.shinyproxy.colors.yml cgv-shinyproxy-colors.conf background-report-email.env > SHA256SUMS
  sha256sum --check --status SHA256SUMS
  touch LISTO"
"""
    src = replace_one(src, 'echo "[3/7]', ready + '\necho "[3/7]')
    return replace_one(src, 'echo "[6/7]', "rssh " + shlex.quote(guard) + '\necho "[6/7]')


def syntax(script):
    subprocess.run(["bash", "-n"], input=script, text=True, check=True)


def run_official(sha, op=None):
    with tempfile.TemporaryDirectory(prefix="cgev-release-") as tmp:
        checkout = Path(tmp) / "fuente"
        subprocess.run(["git", "clone", "--quiet", "--no-checkout", "--shared", str(ROOT), str(checkout)], check=True)
        subprocess.run(["git", "-C", str(checkout), "checkout", "--quiet", "--detach", sha], check=True)
        script = controller(sha, checkout, op)
        syntax(script)
        path = Path(tmp) / "operar.sh"
        path.write_text(script)
        env = {k: v for k, v in os.environ.items() if not k.startswith(("COLORS_", "CGV_", "APP_")) and
               k not in {"REMOTE_TARGET", "REMOTE_PATH", "PUBLIC_HOSTNAME", "SHINYPROXY_IMAGE",
                         "BACKGROUND_REPORT_MEMORY", "REBUILD_R_DEPS", "PERF_RUN_LABEL", "BASH_ENV"}}
        if op:
            env["CGV_IMAGE"] = op[2]
        subprocess.run(["bash", str(path)] + ([] if op else ["--check"]), env=env, check=True)


def public_check():
    subprocess.run(["curl", "--fail", "--silent", "--show-error", "--location", "--max-time", "40",
                    "--output", os.devnull, "--write-out", "Web pública HTTP %{http_code}\n", PUBLIC], check=True)


def verify(expected=None):
    tag, _, sha = live()
    if expected and sha != expected:
        raise ValueError("La versión activa difiere de la esperada: " + tag)
    run_official(sha)
    public_check()
    print("Versión verificada:", tag)


def publish(ref, apply):
    candidate = commit(ref)
    old_tag, old_id, old_sha = live()
    print(f"Producción: {old_tag}\nCandidata:  {candidate}", flush=True)
    rows = history()
    pending = [r for r in rows if r[1] in ("PENDIENTE", "RESTAURANDO") and old_tag in r[2:]]
    if candidate == old_sha:
        if pending and pending[0][1] == "PENDIENTE" and pending[0][3] == old_tag and apply:
            # A previous SSH client may have disconnected after cutover.
            verify(candidate)
            remote(f"touch '{BACKUPS}/{pending[0][0]}-cgev/PUBLICADA'")
        elif pending:
            raise ValueError("Hay una operación sin cerrar: " + pending[0][0])
        print("Ese commit ya está publicado.")
        return
    ancestry = subprocess.run(["git", "-C", str(ROOT), "merge-base", "--is-ancestor", old_sha, candidate])
    if ancestry.returncode:
        raise ValueError("La candidata no incluye la versión activa. Integra sus cambios antes de publicar.")
    if pending:
        raise ValueError("Hay una operación sin cerrar. Revisa su estado antes de publicar: " + pending[0][0])
    stamp = remote("command -v flock >/dev/null && date -u +%Y%m%dT%H%M%SZ", True)
    if not re.fullmatch(STAMP, stamp):
        raise ValueError("No se pudo identificar la operación en Colors.")
    new = "localhost/cgv:release-" + git("rev-parse", "--short=12", candidate) + "-" + stamp
    op = (old_tag, old_id, new, stamp)
    syntax(controller(candidate, Path("/tmp/cgev-plan"), op))
    print(git("log", "--oneline", old_sha + ".." + candidate), flush=True)
    if not apply:
        print("Plan comprobado. Producción sigue en", old_sha[:12])
        return
    backup = BACKUPS + "/" + stamp + "-cgev"
    print("Respaldo en Colors:", backup, "\nComando de recuperación: volver", stamp, flush=True)
    run_official(candidate, op)  # The native script handles failures during and after cutover.
    try:
        verify(candidate)
    except (OSError, ValueError, subprocess.CalledProcessError):
        print("La comprobación adicional falló. Intentando recuperar " + old_tag, file=sys.stderr)
        rollback(stamp)
        raise
    remote(f"touch '{backup}/PUBLICADA'")


def rollback(requested):
    active = configured()  # Recovery must also work when a delegate or worker has failed.
    stamp, _, old, new = select_return(history(), active, requested)
    backup = f"{BACKUPS}/{stamp}-cgev"
    print(f"Restaurando {old} desde {backup}", flush=True)
    remote(f"""cd '{backup}'
test -f LISTO
sha256sum --check --status SHA256SUMS
test "$(cat operacion)" = '{old} {new}'
test "$(sed -n 's/^CGV_IMAGE=//p' '{APP}/.env')" = '{active}'
id=$(cat imagen.id)
if ! podman image exists '{old}'; then podman load -i anterior.oci; fi
if ! podman image exists '{old}'; then podman tag "$id" '{old}'; fi
test "$(podman image inspect '{old}' --format '{{{{.Id}}}}' | sed 's/^sha256://')" = "$id"
bash recuperar.sh
""")
    verify(commit(re.fullmatch(TAG, old).group(1)))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="accion", required=True)
    sub.add_parser("estado", help="consultar la imagen que sirve Colors")
    sub.add_parser("historial", help="listar respaldos del gestor en Colors")
    for action, help_text in (("plan", "comparar sin publicar"), ("publicar", "respaldar, probar y desplegar")):
        sub.add_parser(action, help=help_text).add_argument("revision", help="commit, tag o rama local")
    sub.add_parser("verificar", help="comprobar la web y la versión activa").add_argument("revision", nargs="?")
    sub.add_parser("volver", help="recuperar el respaldo correspondiente a la versión activa").add_argument("operacion", nargs="?")
    args = parser.parse_args()
    os.umask(0o022)  # public source must remain readable by the non-root runtime
    if args.accion == "plan":
        publish(args.revision, False)
    elif args.accion == "publicar":
        with release_lock():
            publish(args.revision, True)
    elif args.accion == "volver":
        with release_lock():
            rollback(args.operacion)
    elif args.accion == "verificar":
        verify(commit(args.revision) if args.revision else None)
    elif args.accion == "estado":
        print("Imagen activa:", live()[0], flush=True)
        public_check()
    else:
        rows = history()
        for stamp, state, old, new in rows:
            print(stamp, state, old, "→", new)
        if not rows:
            print("Todavía no hay publicaciones de este gestor. Los respaldos anteriores siguen en", BACKUPS)


if __name__ == "__main__":
    try:
        main()
    except (ValueError, OSError, subprocess.CalledProcessError) as err:
        # Never echo remote commands, which can include private file paths and recovery scripts.
        if isinstance(err, subprocess.CalledProcessError):
            sys.exit(f"Operación interrumpida (código {err.returncode}). Consulta estado e historial.")
        sys.exit(str(err))

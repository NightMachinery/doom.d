#!/usr/bin/env sh
# -*- mode: sh; sh-shell: sh; -*-
#: Check out every package at the commit recorded in straight-versions.el.
#:
#: Usage:
#:   sh ~/doom.d/bootstrap/lockfile-thaw.sh             # move the checkouts
#:   sh ~/doom.d/bootstrap/lockfile-thaw.sh --dry-run   # only report
#:
#: Prints one line per package repository it moved (or, with --dry-run, would
#: move) on stdout, as `NAME OLD NEW'; warnings and a summary go to stderr. So
#: the caller can tell whether any package changed, and rebuild only then.
#: straight's recipe repositories (melpa, el-get, ...) hold recipes, not code
#: that gets built, so they are thawed too but reported on stderr only.
#:
#: Does what `straight-thaw-versions' does, without Emacs: that function is
#: not reachable from a bare `emacs --batch', which is why the old thaw step
#: in install.sh silently did nothing. The lockfile is parsed as text and
#: never evaluated.
#:
#: Environment:
#:   DOOMDIR        where this config lives          (default ~/doom.d)
#:   DOOMLOCALDIR   package tree                     (default ~/.emacs.d/.local)
#:
#: After a real run, `doom sync' rebuilds what moved. See README.org here for
#: the freeze, review and commit workflow that produces the lockfile.

set -eu

: "${DOOMDIR:=${HOME}/doom.d}"
: "${DOOM_EMACS_DIR:=${HOME}/.emacs.d}"

log()  { printf '==> %s\n' "$*" >&2 ; }
warn() { printf 'warn %s\n' "$*" >&2 ; }
die()  { printf ' err %s\n' "$*" >&2 ; exit 1 ; }

dry=n
case "${1:-}" in
    --dry-run) dry=y ;;
    '') ;;
    *) die "usage: $0 [--dry-run]" ;;
esac

lockfile="${DOOMDIR}/bootstrap/straight-versions.el"
local_dir="${DOOMLOCALDIR:-${DOOM_EMACS_DIR}/.local}"
repos="${local_dir%/}/straight/repos"

[ -f "${lockfile}" ] || die "no lockfile at ${lockfile}"
[ -d "${repos}" ]    || die "no package repositories at ${repos}; run doom sync first"

export GIT_TERMINAL_PROMPT=0

recipe_repos=' melpa gnu-elpa-mirror nongnu-elpa el-get emacsmirror-mirror org-elpa '

#: Report NAME OLD NEW: packages on stdout, recipe repositories on stderr.
report() {
    case "${recipe_repos}" in
        *" $1 "*) log "recipes $1: $2 -> $3" ;;
        *) printf '%s %s %s\n' "$1" "$2" "$3" ;;
    esac
}

same=0 ; moved=0 ; skipped=0
#: One entry per line: ("NAME" . "40-hex-sha"), possibly after the opening
#: paren of the list. The temp file keeps the counters out of a pipe subshell.
entries="$(mktemp)"
trap 'rm -f "${entries}"' EXIT
sed -n 's/.*("\([^"]*\)" \. "\([0-9a-f]\{40\}\)").*/\1 \2/p' "${lockfile}" > "${entries}"

while read -r name sha ; do
    case "${name}" in
        ''|.*|*/*) warn "skipping a suspicious package name: ${name}" ; skipped=$((skipped + 1)) ; continue ;;
    esac
    repo="${repos}/${name}"
    if [ ! -d "${repo}/.git" ] && [ ! -f "${repo}/.git" ] ; then
        warn "${name}: not cloned here; skipping"
        skipped=$((skipped + 1))
        continue
    fi
    head="$(git -C "${repo}" rev-parse HEAD 2>/dev/null || echo none)"
    if [ "${head}" = "${sha}" ] ; then
        same=$((same + 1))
        continue
    fi
    if [ "${dry}" = y ] ; then
        report "${name}" "${head}" "${sha}"
        moved=$((moved + 1))
        continue
    fi
    if [ -n "$(git -C "${repo}" status --porcelain --untracked-files=no 2>/dev/null)" ] ; then
        warn "${name}: has local changes; leaving it at ${head}"
        skipped=$((skipped + 1))
        continue
    fi
    #: Doom clones with depth 1, so the recorded commit may not be present.
    if ! git -C "${repo}" cat-file -e "${sha}^{commit}" 2>/dev/null ; then
        git -C "${repo}" fetch --quiet --depth 1 origin "${sha}" 2>/dev/null \
            || git -C "${repo}" fetch --quiet --unshallow origin 2>/dev/null \
            || git -C "${repo}" fetch --quiet origin 2>/dev/null \
            || true
    fi
    if git -C "${repo}" -c advice.detachedHead=false checkout --quiet --detach "${sha}" 2>/dev/null ; then
        report "${name}" "${head}" "${sha}"
        moved=$((moved + 1))
    else
        warn "${name}: could not check out ${sha}; left at ${head}"
        skipped=$((skipped + 1))
    fi
done < "${entries}"

#: A package cloned since the last freeze floats until the next one.
for dir in "${repos}"/*/ ; do
    name="$(basename "${dir}")"
    awk -v n="${name}" '$1 == n { found = 1 } END { exit !found }' "${entries}" \
        || warn "${name}: cloned but not in the lockfile; the next freeze records it"
done

if [ "${dry}" = y ] ; then
    log "lockfile: ${same} match, ${moved} would move, ${skipped} skipped"
else
    log "lockfile: ${same} match, ${moved} moved, ${skipped} skipped"
fi

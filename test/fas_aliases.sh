#!/bin/sh
# Fas file aliases (`use "f.fas" as m`, Fas_modules): names behind an alias
# are reached only as `m.name` and never clash with the user's own names; a
# file reached both plainly and through an alias is one file; locals shadow
# top-level names; misuse is refused.
set -eu

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
OCAML_FAS=${OCAML_FAS:-$ROOT/_build/default/bin/main.exe}
T=$(mktemp -d)
trap 'rm -rf "$T"' EXIT HUP INT TERM

fail() {
  echo "fas_aliases: $*" >&2
  exit 1
}

run() {
  want=$1
  shift
  env -u FAS_ORACLE "$OCAML_FAS" "$@" -o "$T/out" || fail "compile failed: $*"
  status=0
  "$T/out" >"$T/stdout" || status=$?
  [ "$status" = "$want" ] || fail "$*: exit $status, want $want"
}

refuse() {
  needle=$1
  shift
  status=0
  env -u FAS_ORACLE "$OCAML_FAS" "$@" -o "$T/out" 2>"$T/stderr" || status=$?
  [ "$status" -ne 0 ] || fail "unexpectedly compiled: $*"
  grep -qF -- "$needle" "$T/stderr" || {
    cat "$T/stderr" >&2
    fail "$*: missing \`$needle\`"
  }
}

mkdir -p "$T/m"
cp -r "$ROOT/lib" "$T/lib"

# the lib behind an alias: the user's own os_write, SYS_WRITE, STDOUT and Stat
# clash with lib/os.fas when used plainly
cat >"$T/lib_alias.fas" <<'FAS'
use "lib/vec.fas" as vec

const SYS_WRITE u64 = 1
const STDOUT i32 = 1
struct Stat { a i32 }

fn os_write(fd i32, p addr, n usize) void {
    syscall(SYS_WRITE, zext[u64](fd), p, n)
}

fn sum(v handle[vec.Vec[i32]]) i32 {
    s i32 = 0
    for i usize = 0; i < v.n; i += 1 { s += vec.vec_get(v, i) }
    return s
}

fn main() i32 {
    v vec.Vec[i32] = {}
    vec.vec_push(&v, 40)
    vec.vec_push[i32](&v, 2)
    os_write(STDOUT, c"ok\n", 3)
    n usize = sizeof[vec.Vec[i32]] - sizeof[vec.Vec[i32]]
    return sum(&v) + trunc[i32](n)
}
FAS
run 42 "$T/lib_alias.fas"
[ "$(cat "$T/stdout")" = ok ] || fail "lib_alias: wrong output"

cat >"$T/m/a.fas" <<'FAS'
use "b.fas"
enum Color u8 { Red  Green }
const K i32 = 7
var counter i32 = 0
struct P { x i32 }
fn bump() i32 { counter += 1; return counter }
fn shadow(K i32) i32 { return K + helper() }
FAS
cat >"$T/m/b.fas" <<'FAS'
fn helper() i32 { return 100 }
FAS
# enums, consts, globals (read and assigned), structs; b.fas reached plainly
# and through a's closure is one file; the parameter K shadows a.K
cat >"$T/kinds.fas" <<'FAS'
use "m/a.fas" as a
use "m/b.fas"
fn bump() i32 { return 1000 }
const K i32 = 1
fn main() i32 {
    c a.Color = a.Color.Green
    p a.P = {5}
    x i32 = a.bump() + a.bump()
    y i32 = a.shadow(3)
    z i32 = helper() + a.helper()
    a.counter = 10
    g i32 = if c == a.Color.Green { 1 } else { 0 }
    return x + y + z + a.K + K + g + p.x + a.counter - 300 + bump() - 1000
}
FAS
run 30 "$T/kinds.fas"
nm "$T/out" | grep -q ' a\.bump$' || fail "kinds: no a.bump symbol"

cat >"$T/local_alias.fas" <<'FAS'
use "m/a.fas" as a
fn main() i32 {
    a i32 = 1
    return a
}
FAS
refuse "a local or parameter may not reuse the name" "$T/local_alias.fas"

cat >"$T/missing.fas" <<'FAS'
use "m/a.fas" as a
fn main() i32 { return a.nope() }
FAS
refuse "\`nope\` names no item in" "$T/missing.fas"

cat >"$T/hidden.fas" <<'FAS'
use "m/a.fas" as a
fn main() i32 { return helper() }
FAS
refuse "helper" "$T/hidden.fas"

cat >"$T/twice.fas" <<'FAS'
use "m/a.fas" as a
use "m/b.fas" as a
fn main() i32 { return 0 }
FAS
refuse "is used twice" "$T/twice.fas"

cat >"$T/clash.fas" <<'FAS'
use "m/a.fas" as a
fn a() i32 { return 0 }
fn main() i32 { return 0 }
FAS
refuse "choose another alias" "$T/clash.fas"

echo "fas_aliases: ok"

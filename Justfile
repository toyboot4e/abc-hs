# Just a task runner
# <https://github.com/casey/just>

bundle := "bundler-hs --ghc-version 9.8.4 --lib " + quote(justfile_directory() / "../toy-lib/src") + " --tree-shake-lib --minify --no-format --embed-position before"
just := quote(just_executable()) + " --justfile " + quote(justfile())
clip := if os() == "macos" { "pbcopy" } else { "xclip -sel clip" }

# shows this help message
help:
    @just -l

# runs tj test, passing extra arguments to it
[no-cd]
[no-exit-message]
[positional-arguments]
test problem *args:
    @echo "Building {{problem}}..." >&2
    @cabal build -v0 "{{problem}}-exe" # --ghc-options -DDEBUG
    @shift; tj test -N --directory "{{problem}}/test-cases" -c "$(jq -er --arg exe "exe:{{problem}}-exe" '.["install-plan"][] | select(.["component-name"] == $exe) | .["bin-file"]' dist-newstyle/cache/plan.json)" "$@"

[private]
alias t := test

# runs the executable
[no-cd]
run problem:
    @cabal run -v0 "{{problem}}-exe" # --ghc-options -DDEBUG

[private]
alias r := run

# builds the executable
[no-cd]
[no-exit-message]
build problem:
    @echo "Building {{problem}}..." >&2
    @cabal build -v0 "{{problem}}-exe" # --ghc-options -DDEBUG

[private]
alias b := build

# submits the code, passing extra arguments to tj
[no-cd]
[no-exit-message]
[positional-arguments]
submit problem *args:
    @{{bundle}} "{{problem}}/Main.hs" > "{{problem}}/.submit.hs"
    @shift; cd "{{problem}}" && tj submit "$@"

[private]
alias s := submit

# tests and submits the code, bundling during the test
[no-cd]
[no-exit-message]
[positional-arguments]
test-and-submit problem *args:
    #!/usr/bin/env bash
    set -euo pipefail
    shift
    errors="$(mktemp)"
    trap 'rm -f "$errors"' EXIT
    {{bundle}} "{{problem}}/Main.hs" > "{{problem}}/.submit.hs" 2> "$errors" &
    bundling=$!
    {{just}} test "{{problem}}" "$@"
    status=0
    wait "$bundling" || status=$?
    cat "$errors" >&2
    [ "$status" = 0 ] || exit "$status"
    cd "{{problem}}" && tj submit

[private]
alias ts := test-and-submit

# copies the bundled file
[no-cd]
copy problem:
    @bundled="$({{bundle}} "{{problem}}/Main.hs")" && printf '%s\n' "$bundled" | {{clip}}

[private]
alias c := copy

# test and copy the bundled file, bundling during the test
[no-cd]
[no-exit-message]
[positional-arguments]
test-and-copy problem *args:
    #!/usr/bin/env bash
    set -euo pipefail
    shift
    bundled="$(mktemp)"
    errors="$(mktemp)"
    trap 'rm -f "$bundled" "$errors"' EXIT
    {{bundle}} "{{problem}}/Main.hs" > "$bundled" 2> "$errors" &
    bundling=$!
    {{just}} test "{{problem}}" "$@"
    status=0
    wait "$bundling" || status=$?
    cat "$errors" >&2
    [ "$status" = 0 ] || exit "$status"
    {{clip}} < "$bundled"

[private]
alias tc := test-and-copy

# test-and-copy, browsing the results before the copy
[no-cd]
[no-exit-message]
[positional-arguments]
test-interactive-and-copy problem *args:
    @{{just}} test-and-copy "$@" -i

[private]
alias ti := test-interactive-and-copy

# starts repl
[no-cd]
repl problem:
    cabal repl {{problem}}-exe


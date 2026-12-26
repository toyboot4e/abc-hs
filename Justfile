# Just a task runner
# <https://github.com/casey/just>

bundle := "bundler-hs --lib " + quote(justfile_directory() / "../toy-lib/src") + " --tree-shake-lib --minify --no-format --embed-position before"
clip := if os() == "macos" { "pbcopy" } else { "xclip -sel clip" }

# shows this help message
help:
    @just -l

# runs tj test
[no-cd]
test problem:
    @cabal build "{{problem}}-exe" # --ghc-options -DDEBUG
    @tj test -N --directory "{{problem}}/test-cases" -c "$(cabal list-bin {{problem}}-exe)"

[private]
alias t := test

# runs the executable
[no-cd]
run problem:
    @cabal run "{{problem}}-exe" # --ghc-options -DDEBUG

[private]
alias r := run

# builds the executable
[no-cd]
build problem:
    @cabal build "{{problem}}-exe" # --ghc-options -DDEBUG

[private]
alias b := build

# submits the code
[no-cd]
submit problem:
    @{{bundle}} "{{problem}}/Main.hs" > "{{problem}}/.submit.hs"
    @cd "{{problem}}" && tj submit

[private]
alias s := submit

# tests and submits the code, bundling during the test
[no-cd]
test-and-submit problem:
    #!/usr/bin/env bash
    set -euo pipefail
    {{bundle}} "{{problem}}/Main.hs" > "{{problem}}/.submit.hs" &
    bundling=$!
    {{quote(just_executable())}} --justfile {{quote(justfile())}} test "{{problem}}"
    wait "$bundling"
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
test-and-copy problem:
    #!/usr/bin/env bash
    set -euo pipefail
    bundled="$(mktemp)"
    trap 'rm -f "$bundled"' EXIT
    {{bundle}} "{{problem}}/Main.hs" > "$bundled" &
    bundling=$!
    {{quote(just_executable())}} --justfile {{quote(justfile())}} test "{{problem}}"
    wait "$bundling"
    {{clip}} < "$bundled"

[private]
alias tc := test-and-copy

# starts repl
[no-cd]
repl problem:
    cabal repl {{problem}}-exe


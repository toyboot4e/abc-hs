# Just a task runner
# <https://github.com/casey/just>

bundle := "bundler-hs --lib " + quote(justfile_directory() / "../toy-lib/src") + " --tree-shake-lib --minify --no-format --embed-position before"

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

# submits and tests the code
[no-cd]
test-and-submit problem: && (test problem) (submit problem)

[private]
alias ts := test-and-submit

# test and copy the bundled file
[no-cd]
copy problem:
    #!/usr/bin/env bash
    if [ {{os()}} == "macos" ] ; then
        {{bundle}} "{{problem}}/Main.hs" | pbcopy
    else
        # X Window System
        {{bundle}} "{{problem}}/Main.hs" | xclip -sel clip
    fi

[private]
alias c := copy

# copy the bundled file
[no-cd]
test-and-copy problem: && (test problem) (copy problem)

[private]
alias tc := test-and-copy

# starts repl
[no-cd]
repl problem:
    cabal repl {{problem}}-exe


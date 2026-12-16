set shell := ["bash", "-euo", "pipefail", "-c"]

default:
    @just --list

# Build the Elm web app into web/dist (pass --optimize for release)
build *FLAGS:
    mkdir -p web/dist
    cd web && elm make src/Main.elm {{FLAGS}} --output=dist/elm.js
    cp web/index.html web/dist/index.html
    cp web/style.css web/dist/style.css
    cp web/favicon.svg web/dist/favicon.svg

# Build optimized production bundle
build-release: (build "--optimize")

# Run Elm unit tests
test:
    cd web && elm-test

# Format Elm source files
fmt:
    cd web && elm-format --yes src/ tests/

# Check Elm formatting without modifying files
fmt-check:
    cd web && elm-format --validate src/ tests/

# Launch pi with the proof extension loaded
pi *ARGS: build
    pi -e ./extension/index.ts {{ARGS}}

# Run a standalone demo server with sample diffs (no pi needed)
demo: build
    node --experimental-strip-types extension/demo.ts

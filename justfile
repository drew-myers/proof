set shell := ["bash", "-euo", "pipefail", "-c"]

default:
    @just --list

# Install web npm dependencies
install:
    cd web && npm install

# Build the Elm web app and JS bridge into web/dist
build *FLAGS:
    mkdir -p web/dist
    cd web && elm make src/Main.elm {{FLAGS}} --output=dist/elm.js
    esbuild web/src/bridge.ts --bundle --format=iife --outfile=web/dist/bridge.js
    cp web/index.html web/dist/index.html
    cp web/style.css web/dist/style.css
    cp web/favicon.svg web/dist/favicon.svg

# Build optimized production bundle
build-release:
    mkdir -p web/dist
    cd web && elm make src/Main.elm --optimize --output=dist/elm.js
    esbuild web/src/bridge.ts --bundle --minify --format=iife --outfile=web/dist/bridge.js
    cp web/index.html web/dist/index.html
    cp web/style.css web/dist/style.css
    cp web/favicon.svg web/dist/favicon.svg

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

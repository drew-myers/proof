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
    esbuild web/src/helix-editor.ts --bundle --format=esm --outfile=web/dist/helix-editor.js
    cp web/index.html web/dist/index.html
    esbuild web/styles/main.css --bundle --outfile=web/dist/style.css
    cp web/favicon.svg web/dist/favicon.svg

# Build optimized production bundle
build-release:
    mkdir -p web/dist
    cd web && elm make src/Main.elm --optimize --output=dist/elm.js
    esbuild web/src/bridge.ts --bundle --minify --format=iife --outfile=web/dist/bridge.js
    esbuild web/src/helix-editor.ts --bundle --minify --format=esm --outfile=web/dist/helix-editor.js
    cp web/index.html web/dist/index.html
    esbuild web/styles/main.css --bundle --minify --outfile=web/dist/style.css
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

# Run TypeScript typechecks on web bridge and server modules
typecheck:
    tsc --noEmit --strict --target es2022 --module esnext --moduleResolution bundler --lib es2022,dom web/src/bridge.ts web/src/highlight.ts web/src/helix-editor.ts web/src/helix-languages.ts web/src/helix-motions.ts
    tsc --noEmit --strict --target es2022 --module nodenext --moduleResolution nodenext --allowImportingTsExtensions --skipLibCheck --typeRoots web/node_modules/@types --types node extension/server.ts extension/demo.ts
    esbuild extension/index.ts --bundle --platform=node --format=esm --external:@earendil-works/pi-coding-agent --external:typebox --outfile=/dev/null

# Run formatting check, typecheck, build, and tests
check: fmt-check typecheck build test

# Launch pi with the proof extension loaded
pi *ARGS: build
    pi -e ./extension/index.ts {{ARGS}}

# Run a standalone demo server with sample diffs (no pi needed)
demo: build
    node --experimental-strip-types extension/demo.ts

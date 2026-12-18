# proof

An interactive two-player browser code review scratchpad for [pi](https://github.com/badlogic/pi-mono).

![Proof demo](docs/demo.gif)

Reviewing proposed code changes in a scrolling terminal transcript is awkward when you want to point at exact lines, ask follow-up questions, tweak a signature yourself, or compare edits before touching files on disk. `proof` opens an isolated browser session hooked into your active `pi` session so you and the agent can iterate on diffs and net-new chunks inline, then send the finalized result back to `pi` when you click **Finish**.

## Features

- **Diff and net-new chunks**: Myers line diffing with client-side syntax highlighting across 33 languages (including OCaml, Elm, Rust, TypeScript, Python, Go, Nix, Haskell, SQL, and more).
- **Line-range and chunk-level threads**: Click or drag across line numbers in the gutter to anchor Markdown comment threads, collapse or expand sections, and resolve/reopen threads as you converge.
- **Symmetrical two-player loop**: Queue notes and trigger turns with **Agent Turn** (`Cmd/Ctrl+Shift+Enter`), while the agent can reply in threads (`proof_respond`) or proactively start new threads on lines or chunks (`proof_comment`, or pre-seeded in `proof_open`).
- **Inline proposed edits**: Agents can attach surgical `patch` edits or full `replace_chunk` rewrites inside any thread. You can **Accept**, **Reject** (with a reason), **Dismiss**, or **Request fix**, with automatic revision tracking and anchor reconciliation.
- **Inline Helix editor**: Edit any chunk directly in the browser via a lazily loaded CodeMirror 6 + `codemirror-helix` editor with hybrid relative line numbers, `W`/`E`/`B` motions, `:w`/`:wq`/`:q!`, and per-chunk `localStorage` draft recovery.
- **Light and dark mode**: Editorial typography, adaptive light/dark themes persisted across ephemeral localhost ports, `localStorage` state persistence across reloads, and plain loopback HTTP (no WebSockets or SSE).

## Pi tools & command

| Tool / Command | Purpose |
| --- | --- |
| `proof_open` | Open a browser review session with one or more `diff` or `new` chunks and optional initial `comments`. |
| `proof_respond` | Post replies back into pending threads, optionally attaching a `patch` or `replace_chunk` proposal. |
| `proof_comment` | Proactively start new comment threads on chunks or line ranges (even while the browser tab is idle). |
| `/proof` | Reopen the active review tab in your browser (`/proof close` stops the server). |

While a `proof` session is open, the agent is instructed to treat it as an isolated scratchpad and keep all edits as inline proposals until you click **Finish** (or close cleanly with **Discard**).

## Setup

The development environment is packaged as a Nix flake (`flake.nix`) providing Elm 0.19, `elm-test`, `elm-format`, Node.js, TypeScript, `esbuild`, and `just`.

```bash
git clone git@github.com:drew-myers/proof.git
cd proof
nix develop
just install
just build-release
```

### Using with `pi`

Run a one-off `pi` session with the extension loaded:

```bash
just pi
```

Or add the local clone path to your `pi` settings (`~/.pi/agent/settings.json` under `"packages"`):

```json
{
  "packages": [
    "/path/to/proof"
  ]
}
```

### Standalone demo & checks

```bash
# Run a standalone demo server with sample diffs (no pi needed)
just demo

# Run Elm formatting check, strict TypeScript typechecks, build, and 46 Elm tests
just check
```

## Architecture

- **`extension/`** (`index.ts`, `server.ts`, `demo.ts`): Thin Node HTTP server bound to `127.0.0.1` on an ephemeral port, exposing `/api/init`, `/api/status`, `/api/agent-turn`, `/api/finish`, `/api/discard`, and static assets from `web/dist/`.
- **`web/src/`**: Elm application (`Main`, `Session/*`, `View/*`, `Anchor`, `Chunk`, `Diff`, `Proposal`, `Prompt`, `Codec/*`) owning all review state, diffing, anchor reconciliation, and turn orchestration.
- **`web/src/bridge.ts` & `web/src/helix-editor.ts`**: Thin TypeScript ports for `localStorage`, theme cookies, `highlight.js` syntax tokenization, and a lazily imported `<helix-editor>` Web Component bundle.

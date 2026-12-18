import { css } from "@codemirror/lang-css";
import { go } from "@codemirror/lang-go";
import { html } from "@codemirror/lang-html";
import { javascript } from "@codemirror/lang-javascript";
import { json } from "@codemirror/lang-json";
import { markdown } from "@codemirror/lang-markdown";
import { python } from "@codemirror/lang-python";
import { rust } from "@codemirror/lang-rust";
import { sql } from "@codemirror/lang-sql";
import { yaml } from "@codemirror/lang-yaml";
import { StreamLanguage } from "@codemirror/language";
import { diff as diffMode } from "@codemirror/legacy-modes/mode/diff";
import { dockerFile } from "@codemirror/legacy-modes/mode/dockerfile";
import { elm } from "@codemirror/legacy-modes/mode/elm";
import { haskell } from "@codemirror/legacy-modes/mode/haskell";
import { lua } from "@codemirror/legacy-modes/mode/lua";
import { oCaml } from "@codemirror/legacy-modes/mode/mllike";
import { ruby } from "@codemirror/legacy-modes/mode/ruby";
import { shell } from "@codemirror/legacy-modes/mode/shell";
import { swift } from "@codemirror/legacy-modes/mode/swift";
import { toml } from "@codemirror/legacy-modes/mode/toml";
import type { Extension } from "@codemirror/state";

function normalizeName(explicitLanguage: string | null | undefined, title: string): string | null {
  if (explicitLanguage && explicitLanguage.trim().length > 0) {
    return explicitLanguage.trim().toLowerCase();
  }

  const base = title.split(/[\\/]/).pop()?.trim() ?? "";
  const lower = base.toLowerCase();
  if (lower === "dockerfile" || lower.startsWith("dockerfile.")) {
    return "dockerfile";
  }

  const dotIdx = lower.lastIndexOf(".");
  if (dotIdx <= 0 || dotIdx === lower.length - 1) {
    return null;
  }
  return lower.slice(dotIdx + 1);
}

export function resolveEditorLanguage(
  explicitLanguage: string | null | undefined,
  title: string,
): Extension[] {
  const key = normalizeName(explicitLanguage, title);
  if (!key) {
    return [];
  }

  switch (key) {
    case "ts":
    case "mts":
    case "cts":
    case "typescript":
      return [javascript({ typescript: true })];
    case "tsx":
      return [javascript({ typescript: true, jsx: true })];
    case "js":
    case "mjs":
    case "cjs":
    case "javascript":
      return [javascript()];
    case "jsx":
      return [javascript({ jsx: true })];
    case "py":
    case "pyi":
    case "python":
      return [python()];
    case "json":
    case "jsonc":
      return [json()];
    case "css":
      return [css()];
    case "html":
    case "htm":
    case "svg":
    case "xml":
      return [html()];
    case "md":
    case "markdown":
      return [markdown()];
    case "rs":
    case "rust":
      return [rust()];
    case "go":
    case "golang":
      return [go()];
    case "sql":
      return [sql()];
    case "yml":
    case "yaml":
      return [yaml()];
    case "elm":
      return [StreamLanguage.define(elm)];
    case "sh":
    case "bash":
    case "zsh":
    case "shell":
      return [StreamLanguage.define(shell)];
    case "toml":
      return [StreamLanguage.define(toml)];
    case "rb":
    case "ruby":
      return [StreamLanguage.define(ruby)];
    case "dockerfile":
    case "docker":
      return [StreamLanguage.define(dockerFile)];
    case "hs":
    case "haskell":
      return [StreamLanguage.define(haskell)];
    case "ml":
    case "mli":
    case "ocaml":
      return [StreamLanguage.define(oCaml)];
    case "lua":
      return [StreamLanguage.define(lua)];
    case "swift":
      return [StreamLanguage.define(swift)];
    case "diff":
    case "patch":
      return [StreamLanguage.define(diffMode)];
    default:
      return [];
  }
}

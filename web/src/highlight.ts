import hljs from "highlight.js/lib/core";
import bash from "highlight.js/lib/languages/bash";
import c from "highlight.js/lib/languages/c";
import clojure from "highlight.js/lib/languages/clojure";
import cpp from "highlight.js/lib/languages/cpp";
import css from "highlight.js/lib/languages/css";
import diff from "highlight.js/lib/languages/diff";
import dockerfile from "highlight.js/lib/languages/dockerfile";
import elixir from "highlight.js/lib/languages/elixir";
import elm from "highlight.js/lib/languages/elm";
import go from "highlight.js/lib/languages/go";
import graphql from "highlight.js/lib/languages/graphql";
import haskell from "highlight.js/lib/languages/haskell";
import ini from "highlight.js/lib/languages/ini";
import java from "highlight.js/lib/languages/java";
import javascript from "highlight.js/lib/languages/javascript";
import json from "highlight.js/lib/languages/json";
import kotlin from "highlight.js/lib/languages/kotlin";
import lisp from "highlight.js/lib/languages/lisp";
import lua from "highlight.js/lib/languages/lua";
import makefile from "highlight.js/lib/languages/makefile";
import markdown from "highlight.js/lib/languages/markdown";
import nix from "highlight.js/lib/languages/nix";
import ocaml from "highlight.js/lib/languages/ocaml";
import python from "highlight.js/lib/languages/python";
import ruby from "highlight.js/lib/languages/ruby";
import rust from "highlight.js/lib/languages/rust";
import scss from "highlight.js/lib/languages/scss";
import shell from "highlight.js/lib/languages/shell";
import sql from "highlight.js/lib/languages/sql";
import swift from "highlight.js/lib/languages/swift";
import typescript from "highlight.js/lib/languages/typescript";
import xml from "highlight.js/lib/languages/xml";
import yaml from "highlight.js/lib/languages/yaml";

hljs.registerLanguage("bash", bash);
hljs.registerLanguage("c", c);
hljs.registerLanguage("clojure", clojure);
hljs.registerLanguage("cpp", cpp);
hljs.registerLanguage("css", css);
hljs.registerLanguage("diff", diff);
hljs.registerLanguage("dockerfile", dockerfile);
hljs.registerLanguage("elixir", elixir);
hljs.registerLanguage("elm", elm);
hljs.registerLanguage("go", go);
hljs.registerLanguage("graphql", graphql);
hljs.registerLanguage("haskell", haskell);
hljs.registerLanguage("ini", ini);
hljs.registerLanguage("java", java);
hljs.registerLanguage("javascript", javascript);
hljs.registerLanguage("json", json);
hljs.registerLanguage("kotlin", kotlin);
hljs.registerLanguage("lisp", lisp);
hljs.registerLanguage("lua", lua);
hljs.registerLanguage("makefile", makefile);
hljs.registerLanguage("markdown", markdown);
hljs.registerLanguage("nix", nix);
hljs.registerLanguage("ocaml", ocaml);
hljs.registerLanguage("python", python);
hljs.registerLanguage("ruby", ruby);
hljs.registerLanguage("rust", rust);
hljs.registerLanguage("scss", scss);
hljs.registerLanguage("shell", shell);
hljs.registerLanguage("sql", sql);
hljs.registerLanguage("swift", swift);
hljs.registerLanguage("typescript", typescript);
hljs.registerLanguage("xml", xml);
hljs.registerLanguage("yaml", yaml);

export interface SyntaxToken {
  c: string;
  t: string;
}

const EXTENSION_MAP: Record<string, string> = {
  ts: "typescript",
  tsx: "typescript",
  mts: "typescript",
  cts: "typescript",
  js: "javascript",
  jsx: "javascript",
  mjs: "javascript",
  cjs: "javascript",
  elm: "elm",
  nix: "nix",
  py: "python",
  rs: "rust",
  go: "go",
  json: "json",
  css: "css",
  scss: "scss",
  html: "xml",
  htm: "xml",
  xml: "xml",
  svg: "xml",
  md: "markdown",
  markdown: "markdown",
  sh: "bash",
  bash: "bash",
  zsh: "bash",
  sql: "sql",
  yaml: "yaml",
  yml: "yaml",
  toml: "ini",
  ini: "ini",
  c: "c",
  h: "c",
  cc: "cpp",
  cpp: "cpp",
  cxx: "cpp",
  hpp: "cpp",
  rb: "ruby",
  java: "java",
  kt: "kotlin",
  kts: "kotlin",
  swift: "swift",
  ex: "elixir",
  exs: "elixir",
  hs: "haskell",
  ml: "ocaml",
  mli: "ocaml",
  clj: "clojure",
  cljs: "clojure",
  cljc: "clojure",
  edn: "clojure",
  lisp: "lisp",
  rkt: "lisp",
  scm: "lisp",
  el: "lisp",
  lua: "lua",
  gql: "graphql",
  graphql: "graphql",
  diff: "diff",
  patch: "diff",
};

const ALIAS_MAP: Record<string, string> = {
  ts: "typescript",
  tsx: "typescript",
  js: "javascript",
  jsx: "javascript",
  py: "python",
  rs: "rust",
  sh: "bash",
  zsh: "bash",
  yml: "yaml",
  toml: "ini",
  html: "xml",
  svg: "xml",
  md: "markdown",
  rb: "ruby",
  kt: "kotlin",
  hs: "haskell",
  ml: "ocaml",
  mli: "ocaml",
  ex: "elixir",
  clj: "clojure",
  rkt: "lisp",
  racket: "lisp",
  scheme: "lisp",
};

export function resolveLanguage(explicitLanguage: string | null, title: string): string | null {
  if (explicitLanguage && explicitLanguage.trim().length > 0) {
    const normalized = explicitLanguage.trim().toLowerCase();
    const mapped = ALIAS_MAP[normalized] ?? normalized;
    if (hljs.getLanguage(mapped)) {
      return mapped;
    }
  }

  // Extract the first path-like token before prose separators (" — ", " - ", whitespace).
  const candidate = title.split(/\s+[—–-]\s+|\s+/)[0] ?? "";
  const basename = candidate.split("/").pop()?.toLowerCase() ?? "";

  if (basename === "dockerfile") {
    return "dockerfile";
  }
  if (basename === "makefile" || basename === "justfile") {
    return "makefile";
  }

  const dotIdx = basename.lastIndexOf(".");
  if (dotIdx > 0 && dotIdx < basename.length - 1) {
    const ext = basename.slice(dotIdx + 1);
    const lang = EXTENSION_MAP[ext];
    if (lang && hljs.getLanguage(lang)) {
      return lang;
    }
  }

  return null;
}

function normalizeBuffer(raw: string): string | null {
  if (raw.length === 0) {
    return null;
  }
  const normalized = raw.replace(/\r\n/g, "\n").replace(/\r/g, "\n");
  return normalized.endsWith("\n") ? normalized.slice(0, -1) : normalized;
}

function mapHljsClasses(classNames: string[]): string {
  for (let i = classNames.length - 1; i >= 0; i--) {
    const cls = classNames[i];
    if (cls === "hljs-comment" || cls === "hljs-doctag" || cls === "hljs-quote") {
      return "tok-comment";
    }
    if (cls === "hljs-keyword" || cls === "hljs-selector-tag") {
      return "tok-keyword";
    }
    if (cls === "hljs-string" || cls === "hljs-regexp" || cls === "hljs-template-variable") {
      return "tok-string";
    }
    if (cls === "hljs-type" || cls === "hljs-built_in" || cls === "hljs-class" || cls === "class_") {
      return "tok-type";
    }
    if (cls === "hljs-number" || cls === "hljs-literal" || cls === "hljs-symbol" || cls === "hljs-bullet") {
      return "tok-literal";
    }
    if (cls === "hljs-title" || cls === "hljs-section" || cls === "hljs-name") {
      return "tok-title";
    }
    if (
      cls === "hljs-attr" ||
      cls === "hljs-attribute" ||
      cls === "hljs-property" ||
      cls === "hljs-selector-class" ||
      cls === "hljs-selector-id"
    ) {
      return "tok-attr";
    }
    if (cls === "hljs-meta" || cls === "hljs-tag" || cls === "hljs-subst") {
      return "tok-meta";
    }
  }
  return "";
}

export function highlightLines(raw: string, language: string | null): SyntaxToken[][] {
  if (!language || !hljs.getLanguage(language)) {
    return [];
  }

  const text = normalizeBuffer(raw);
  if (text === null) {
    return [];
  }

  let html: string;
  try {
    html = hljs.highlight(text, { language, ignoreIllegals: true }).value;
  } catch {
    return [];
  }

  const template = document.createElement("template");
  template.innerHTML = html;

  const lines: SyntaxToken[][] = [[]];

  function pushText(segment: string, tokenClass: string): void {
    const parts = segment.split("\n");
    for (let i = 0; i < parts.length; i++) {
      if (i > 0) {
        lines.push([]);
      }
      const part = parts[i];
      if (part.length === 0) {
        continue;
      }
      const currentLine = lines[lines.length - 1];
      const prev = currentLine[currentLine.length - 1];
      if (prev && prev.c === tokenClass) {
        prev.t += part;
      } else {
        currentLine.push({ c: tokenClass, t: part });
      }
    }
  }

  function walk(node: Node, classStack: string[]): void {
    if (node.nodeType === Node.TEXT_NODE) {
      pushText(node.textContent ?? "", mapHljsClasses(classStack));
      return;
    }
    if (node.nodeType === Node.ELEMENT_NODE) {
      const el = node as HTMLElement;
      const added = el.className ? el.className.split(/\s+/).filter(Boolean) : [];
      const nextStack = added.length > 0 ? classStack.concat(added) : classStack;
      for (const child of el.childNodes) {
        walk(child, nextStack);
      }
    }
  }

  for (const child of template.content.childNodes) {
    walk(child, []);
  }

  return lines;
}

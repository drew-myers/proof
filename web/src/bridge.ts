import { highlightLines, resolveLanguage } from "./highlight";

interface HighlightJob {
  chunkId: string;
  rev: number;
  language: string | null;
  title: string;
  base: string | null;
  current: string;
}

interface ElmPorts {
  saveState: { subscribe(cb: (arg: { sessionId: string; payload: unknown }) => void): void };
  clearState: { subscribe(cb: (sessionId: string) => void): void };
  requestHighlights: { subscribe(cb: (jobs: HighlightJob[]) => void): void };
  highlightsReady: { send(payload: unknown): void };
  setTheme: { subscribe(cb: (theme: string) => void): void };
  systemThemeChanged: { send(isDark: boolean): void };
  loadHelixEditor: { subscribe(cb: () => void): void };
  agentTurnShortcut: { send(payload: null): void };
}

declare global {
  interface Window {
    Elm: {
      Main: {
        init(opts: { flags: unknown }): { ports: ElmPorts };
      };
    };
  }
}

function readStoredTheme(): "light" | "dark" | null {
  for (const part of document.cookie.split(";")) {
    const [rawName, ...rest] = part.trim().split("=");
    if (rawName === "proof_theme") {
      const val = rest.join("=");
      if (val === "light" || val === "dark") {
        return val;
      }
    }
  }
  return null;
}

const darkMedia = window.matchMedia("(prefers-color-scheme: dark)");
const storedTheme = readStoredTheme();
if (storedTheme) {
  document.documentElement.dataset.theme = storedTheme;
}
const initialDark = storedTheme ? storedTheme === "dark" : darkMedia.matches;

const sessionId = new URLSearchParams(window.location.search).get("session");
let savedState: unknown = null;

if (sessionId) {
  try {
    const raw = window.localStorage.getItem(`proof:${sessionId}`);
    if (raw) {
      savedState = JSON.parse(raw);
    }
  } catch (err) {
    console.error("Failed to parse saved proof state:", err);
    savedState = { corrupt: true };
  }
}

const app = window.Elm.Main.init({
  flags: {
    savedState,
    isDark: initialDark,
  },
});

app.ports.saveState.subscribe(({ sessionId: id, payload }) => {
  try {
    window.localStorage.setItem(`proof:${id}`, JSON.stringify(payload));
  } catch (err) {
    console.error("Failed to save proof state:", err);
  }
});

app.ports.clearState.subscribe((id) => {
  try {
    window.localStorage.removeItem(`proof:${id}`);
    const draftPrefix = `proof:draft:${id}:`;
    const toRemove: string[] = [];
    for (let i = 0; i < window.localStorage.length; i++) {
      const key = window.localStorage.key(i);
      if (key && key.startsWith(draftPrefix)) {
        toRemove.push(key);
      }
    }
    for (const key of toRemove) {
      window.localStorage.removeItem(key);
    }
  } catch (err) {
    console.error("Failed to clear proof state:", err);
  }
});

let helixBundlePromise: Promise<unknown> | null = null;

app.ports.loadHelixEditor.subscribe(() => {
  if (window.customElements.get("helix-editor") || helixBundlePromise) {
    return;
  }
  const bundleUrl = "/helix-editor.js";
  helixBundlePromise = import(bundleUrl).catch((err) => {
    helixBundlePromise = null;
    console.error("Failed to load Helix editor bundle:", err);
  });
});

app.ports.setTheme.subscribe((theme) => {
  if (theme === "light" || theme === "dark") {
    document.documentElement.dataset.theme = theme;
    // Cookies on 127.0.0.1 are shared across ephemeral ports so the choice persists across sessions.
    document.cookie = `proof_theme=${theme}; path=/; max-age=31536000; samesite=lax`;
  }
});

darkMedia.addEventListener("change", (ev) => {
  if (!document.documentElement.dataset.theme) {
    app.ports.systemThemeChanged.send(ev.matches);
  }
});

app.ports.requestHighlights.subscribe((jobs) => {
  const results = jobs.map((job) => {
    const lang = resolveLanguage(job.language, job.title);
    return {
      chunkId: job.chunkId,
      rev: job.rev,
      language: lang,
      oldLines: job.base !== null ? highlightLines(job.base, lang) : [],
      newLines: highlightLines(job.current, lang),
    };
  });
  app.ports.highlightsReady.send(results);
});

document.addEventListener("keydown", (ev) => {
  if (ev.defaultPrevented || ev.repeat || ev.isComposing) {
    return;
  }
  if (ev.key !== "Enter" || !ev.shiftKey || !(ev.metaKey || ev.ctrlKey)) {
    return;
  }
  if (ev.target instanceof Element && ev.target.closest("helix-editor")) {
    return;
  }
  // Prevent Enter from activating whichever button currently holds focus (such as Reopen).
  ev.preventDefault();
  app.ports.agentTurnShortcut.send(null);
});

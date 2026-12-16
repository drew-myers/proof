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
  try {
    const val = window.localStorage.getItem("proof:theme");
    if (val === "light" || val === "dark") {
      return val;
    }
  } catch {
    // Ignore storage access errors.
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
  } catch (err) {
    console.error("Failed to clear proof state:", err);
  }
});

app.ports.setTheme.subscribe((theme) => {
  if (theme === "light" || theme === "dark") {
    document.documentElement.dataset.theme = theme;
    try {
      window.localStorage.setItem("proof:theme", theme);
    } catch {
      // Ignore storage access errors.
    }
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

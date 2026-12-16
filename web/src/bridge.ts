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

const app = window.Elm.Main.init({ flags: savedState });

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

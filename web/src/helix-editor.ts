import {
  bracketMatching,
  HighlightStyle,
  indentOnInput,
  syntaxHighlighting,
} from "@codemirror/language";
import { EditorState, type Extension } from "@codemirror/state";
import {
  EditorView,
  gutter,
  GutterMarker,
  highlightActiveLine,
  highlightActiveLineGutter,
} from "@codemirror/view";
import { tags } from "@lezer/highlight";
import { commands, helix, pathRegister, type TypableCommand } from "codemirror-helix";
import { resolveEditorLanguage } from "./helix-languages";
import { longWordMotions } from "./helix-motions";

class RelativeLineMarker extends GutterMarker {
  readonly label: string;

  constructor(label: string) {
    super();
    this.label = label;
  }

  eq(other: RelativeLineMarker): boolean {
    return this.label === other.label;
  }

  toDOM(): Node {
    return document.createTextNode(this.label);
  }
}

function relativeLineNumbers(): Extension {
  const formatLine = (state: EditorState, lineNo: number): string => {
    const cursorLine = state.doc.lineAt(state.selection.main.head).number;
    return String(lineNo === cursorLine ? lineNo : Math.abs(lineNo - cursorLine));
  };

  return gutter({
    class: "cm-lineNumbers",
    renderEmptyElements: false,
    lineMarker(view, line) {
      const lineNo = view.state.doc.lineAt(line.from).number;
      return new RelativeLineMarker(formatLine(view.state, lineNo));
    },
    lineMarkerChange(update) {
      if (!update.selectionSet && !update.docChanged) {
        return false;
      }
      const prevLine = update.startState.doc.lineAt(update.startState.selection.main.head).number;
      const nextLine = update.state.doc.lineAt(update.state.selection.main.head).number;
      return prevLine !== nextLine || update.docChanged;
    },
    initialSpacer(view) {
      return new RelativeLineMarker(String(Math.max(99, view.state.doc.lines)));
    },
    updateSpacer(spacer, update) {
      const next = String(Math.max(99, update.view.state.doc.lines));
      return spacer instanceof RelativeLineMarker && spacer.label === next
        ? spacer
        : new RelativeLineMarker(next);
    },
  });
}

const proofHighlightStyle = HighlightStyle.define([
  { tag: [tags.comment, tags.lineComment, tags.blockComment, tags.docComment], color: "var(--tok-comment)", fontStyle: "italic" },
  { tag: [tags.keyword, tags.controlKeyword, tags.operatorKeyword, tags.definitionKeyword, tags.moduleKeyword, tags.modifier], color: "var(--tok-keyword)", fontWeight: "500" },
  { tag: [tags.string, tags.special(tags.string), tags.regexp, tags.character], color: "var(--tok-string)" },
  { tag: [tags.typeName, tags.className, tags.namespace, tags.tagName, tags.standard(tags.typeName)], color: "var(--tok-type)" },
  { tag: [tags.number, tags.integer, tags.float, tags.bool, tags.null, tags.atom, tags.self], color: "var(--tok-literal)" },
  { tag: [tags.function(tags.variableName), tags.function(tags.propertyName), tags.definition(tags.variableName), tags.labelName], color: "var(--tok-title)" },
  { tag: [tags.attributeName, tags.propertyName, tags.special(tags.variableName)], color: "var(--tok-attr)" },
  { tag: [tags.meta, tags.processingInstruction, tags.annotation], color: "var(--tok-meta)" },
  { tag: tags.heading, color: "var(--tok-title)", fontWeight: "600" },
  { tag: tags.emphasis, fontStyle: "italic" },
  { tag: tags.strong, fontWeight: "600" },
  { tag: tags.link, color: "var(--accent)", textDecoration: "underline" },
  { tag: tags.inserted, color: "var(--add-ink)" },
  { tag: tags.deleted, color: "var(--del-ink)" },
]);

const proofEditorTheme = EditorView.theme({
  "&": {
    backgroundColor: "var(--page)",
    color: "var(--ink)",
    fontFamily: "var(--mono)",
    fontSize: "13px",
    lineHeight: "1.6",
  },
  "&.cm-focused": {
    outline: "none",
  },
  ".cm-scroller": {
    fontFamily: "var(--mono)",
    lineHeight: "1.6",
    overflow: "auto",
    maxHeight: "70vh",
  },
  ".cm-content": {
    padding: "10px 0",
    caretColor: "var(--accent)",
  },
  ".cm-line": {
    padding: "0 14px 0 8px",
  },
  ".cm-gutters": {
    backgroundColor: "var(--page)",
    color: "var(--muted-light)",
    borderRight: "1px dotted var(--rule)",
    minWidth: "44px",
  },
  ".cm-lineNumbers .cm-gutterElement": {
    padding: "0 10px 0 8px",
    fontSize: "11.5px",
    fontVariantNumeric: "tabular-nums",
  },
  ".cm-activeLine": {
    backgroundColor: "var(--tint)",
  },
  ".cm-activeLineGutter": {
    backgroundColor: "var(--tint)",
    color: "var(--ink-soft)",
  },
  ".cm-selectionBackground, &.cm-focused > .cm-scroller > .cm-selectionLayer .cm-selectionBackground": {
    backgroundColor: "var(--accent-wash)",
  },
  ".cm-cursor, .cm-dropCursor": {
    borderLeftColor: "var(--accent)",
    borderLeftWidth: "2px",
  },
  ".cm-hx-block-cursor .cm-hx-cursor": {
    backgroundColor: "var(--accent)",
    color: "var(--accent-ink)",
  },
  ".cm-hx-block-cursor .cm-hx-cursor span": {
    color: "var(--accent-ink)",
  },
  ".cm-panels": {
    backgroundColor: "var(--tint)",
    color: "var(--ink)",
    borderTop: "1px solid var(--rule)",
    fontFamily: "var(--mono)",
    fontSize: "12px",
  },
  ".cm-panels.cm-panels-bottom": {
    borderTop: "1px solid var(--rule)",
  },
  ".cm-hx-status-panel": {
    padding: "4px 12px",
    backgroundColor: "var(--tint)",
    color: "var(--ink-soft)",
    fontFamily: "var(--mono)",
    fontSize: "11.5px",
  },
  ".cm-hx-command-panel": {
    padding: "4px 12px",
    backgroundColor: "var(--page)",
    borderTop: "1px dotted var(--rule-mid)",
    color: "var(--ink)",
    fontFamily: "var(--mono)",
    fontSize: "12px",
  },
  ".cm-hx-command-input": {
    backgroundColor: "transparent",
    color: "var(--ink)",
    fontFamily: "var(--mono)",
    fontSize: "12px",
    outline: "none",
    border: "none",
  },
  ".cm-hx-command-popup": {
    backgroundColor: "var(--page)",
    border: "1px solid var(--rule-mid)",
    color: "var(--ink)",
    fontFamily: "var(--mono)",
    fontSize: "12px",
    zIndex: "20",
  },
  ".cm-hx-selected-option": {
    backgroundColor: "var(--accent-wash)",
    color: "var(--accent)",
  },
  ".cm-matchingBracket": {
    backgroundColor: "var(--accent-wash)",
    outline: "1px solid var(--rule-mid)",
  },
});

function draftStorageKey(sessionId: string, chunkId: string, baseRev: string): string {
  return `proof:draft:${sessionId}:${chunkId}:${baseRev}`;
}

class HelixEditorElement extends HTMLElement {
  private view: EditorView | null = null;
  private initialText = "";
  private savedText = "";
  private modifiedSinceWrite = false;
  private hasWritten = false;
  private lastReportedDirty = false;
  private saveTimer: number | null = null;
  private statusNoticeEl: HTMLElement | null = null;
  private initialDocProp: string | null = null;

  set initialDoc(val: string) {
    this.initialDocProp = val;
    if (this.isConnected && !this.view) {
      this.mountEditor();
    }
  }

  get initialDoc(): string {
    return this.initialDocProp ?? "";
  }

  connectedCallback(): void {
    // Rescue own property if Elm set initialDoc before the lazy bundle upgraded this element.
    if (Object.prototype.hasOwnProperty.call(this, "initialDoc")) {
      const existing = (this as unknown as { initialDoc: string }).initialDoc;
      delete (this as unknown as { initialDoc?: string }).initialDoc;
      this.initialDocProp = existing;
    }
    if (this.initialDocProp !== null && !this.view) {
      this.mountEditor();
    }
  }

  disconnectedCallback(): void {
    if (this.saveTimer !== null) {
      window.clearTimeout(this.saveTimer);
      this.saveTimer = null;
    }
    if (this.view) {
      this.view.destroy();
      this.view = null;
    }
  }

  private getKey(): string | null {
    const sessionId = this.dataset.sessionId ?? "";
    const chunkId = this.dataset.chunkId ?? "";
    const baseRev = this.dataset.baseRev ?? "0";
    if (!sessionId || !chunkId) {
      return null;
    }
    return draftStorageKey(sessionId, chunkId, baseRev);
  }

  private clearDraft(): void {
    if (this.saveTimer !== null) {
      window.clearTimeout(this.saveTimer);
      this.saveTimer = null;
    }
    const key = this.getKey();
    if (!key) {
      return;
    }
    try {
      window.localStorage.removeItem(key);
    } catch {
      // Ignore storage errors on cleanup.
    }
  }

  private scheduleDraftSave(text: string): void {
    if (this.saveTimer !== null) {
      window.clearTimeout(this.saveTimer);
    }
    const key = this.getKey();
    if (!key) {
      return;
    }
    this.saveTimer = window.setTimeout(() => {
      this.saveTimer = null;
      try {
        if (text === this.initialText && !this.hasWritten) {
          window.localStorage.removeItem(key);
        } else {
          window.localStorage.setItem(key, text);
        }
      } catch {
        // Ignore storage quota errors.
      }
    }, 250);
  }

  private emitDirtyIfChanged(nextDirty: boolean): void {
    if (nextDirty === this.lastReportedDirty) {
      return;
    }
    this.lastReportedDirty = nextDirty;
    this.dispatchEvent(
      new CustomEvent("helix-dirty", {
        detail: nextDirty,
        bubbles: true,
      }),
    );
  }

  private finishCommit(text: string): void {
    this.clearDraft();
    if (text !== this.initialText) {
      this.dispatchEvent(
        new CustomEvent("helix-commit", {
          detail: text,
          bubbles: true,
        }),
      );
    } else {
      this.dispatchEvent(
        new CustomEvent("helix-cancel", {
          bubbles: true,
        }),
      );
    }
  }

  private finishCancel(): void {
    this.clearDraft();
    this.dispatchEvent(
      new CustomEvent("helix-cancel", {
        bubbles: true,
      }),
    );
  }

  private mountEditor(): void {
    this.initialText = this.initialDocProp ?? "";
    this.savedText = this.initialText;
    this.modifiedSinceWrite = false;
    this.hasWritten = false;
    this.lastReportedDirty = false;

    const title = this.dataset.title ?? "";
    const language = this.dataset.language ?? "";

    let startDoc = this.initialText;
    let restoredDraft = false;
    const key = this.getKey();
    if (key) {
      try {
        const stored = window.localStorage.getItem(key);
        if (stored !== null && stored !== this.initialText) {
          startDoc = stored;
          this.modifiedSinceWrite = true;
          restoredDraft = true;
        }
      } catch {
        // Ignore storage read errors.
      }
    }

    this.innerHTML = "";

    const bar = document.createElement("div");
    bar.className = "helix-toolbar";

    const hints = document.createElement("div");
    hints.className = "helix-hints";
    hints.innerHTML =
      `<span class="helix-kicker">Helix</span>` +
      `<span class="thread-dot">·</span>` +
      `<span><code>:w</code> write</span>` +
      `<span><code>:wq</code> apply</span>` +
      `<span><code>:q!</code> discard</span>`;

    this.statusNoticeEl = document.createElement("span");
    this.statusNoticeEl.className = "helix-notice";
    if (restoredDraft) {
      this.statusNoticeEl.textContent = "Restored unsaved draft";
    }

    const actions = document.createElement("div");
    actions.className = "helix-actions";

    const cancelBtn = document.createElement("button");
    cancelBtn.type = "button";
    cancelBtn.className = "btn btn-subtle";
    cancelBtn.textContent = "Cancel (:q!)";
    cancelBtn.addEventListener("click", () => this.finishCancel());

    const applyBtn = document.createElement("button");
    applyBtn.type = "button";
    applyBtn.className = "btn btn-accept";
    applyBtn.textContent = "Apply (:wq)";
    applyBtn.addEventListener("click", () => {
      const current = this.view ? this.view.state.doc.toString() : this.savedText;
      this.finishCommit(current);
    });

    actions.appendChild(this.statusNoticeEl);
    actions.appendChild(cancelBtn);
    actions.appendChild(applyBtn);

    bar.appendChild(hints);
    bar.appendChild(actions);

    const host = document.createElement("div");
    host.className = "helix-cm-host";

    this.appendChild(bar);
    this.appendChild(host);

    const helixCommands: TypableCommand[] = [
      {
        name: "write",
        aliases: ["w"],
        help: "Write staged draft (use :q to apply and close)",
        handler: (view) => {
          const text = view.state.doc.toString();
          this.savedText = text;
          this.hasWritten = true;
          this.modifiedSinceWrite = false;
          this.scheduleDraftSave(text);
          this.emitDirtyIfChanged(this.savedText !== this.initialText);
          if (this.statusNoticeEl) {
            this.statusNoticeEl.textContent = "Written — :q to apply";
          }
          return { message: "Written — :q to apply and close" };
        },
      },
      {
        name: "quit",
        aliases: ["q"],
        help: "Close editor (applies written draft; refuses if unsaved edits exist)",
        handler: () => {
          if (this.modifiedSinceWrite) {
            return {
              message: "Unsaved changes — use :w / :wq to apply, or :q! to discard",
              error: true,
            };
          }
          this.finishCommit(this.savedText);
          return undefined;
        },
      },
      {
        name: "quit!",
        aliases: ["q!"],
        help: "Discard all edits and close editor",
        handler: () => {
          this.finishCancel();
          return undefined;
        },
      },
      {
        name: "write-quit",
        aliases: ["wq", "x"],
        help: "Apply edits to chunk and close editor",
        handler: (view) => {
          this.finishCommit(view.state.doc.toString());
          return undefined;
        },
      },
    ];

    const state = EditorState.create({
      doc: startDoc,
      extensions: [
        relativeLineNumbers(),
        highlightActiveLine(),
        highlightActiveLineGutter(),
        indentOnInput(),
        bracketMatching(),
        syntaxHighlighting(proofHighlightStyle),
        ...resolveEditorLanguage(language, title),
        helix({
          config: {
            "editor.cursor-shape.insert": "bar",
          },
        }),
        pathRegister.of(title),
        commands.of(helixCommands),
        longWordMotions(),
        proofEditorTheme,
        EditorView.updateListener.of((update) => {
          if (!update.docChanged) {
            return;
          }
          const nextText = update.state.doc.toString();
          this.modifiedSinceWrite = nextText !== this.savedText;
          if (this.statusNoticeEl && this.modifiedSinceWrite) {
            this.statusNoticeEl.textContent = "Modified";
          }
          this.scheduleDraftSave(nextText);
          this.emitDirtyIfChanged(this.modifiedSinceWrite || nextText !== this.initialText);
        }),
      ],
    });

    this.view = new EditorView({
      state,
      parent: host,
    });

    if (restoredDraft) {
      this.emitDirtyIfChanged(true);
    }

    window.requestAnimationFrame(() => {
      this.view?.focus();
    });
  }
}

if (!window.customElements.get("helix-editor")) {
  window.customElements.define("helix-editor", HelixEditorElement);
}

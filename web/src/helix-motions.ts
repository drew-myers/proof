import { EditorSelection, type Extension, type SelectionRange } from "@codemirror/state";
import { type EditorView, keymap } from "@codemirror/view";
import { resetMode } from "codemirror-helix";

type HelixMode = {
  kind: "NOR" | "SEL";
  count: number;
  hasCount: boolean;
};

function readHelixMode(view: EditorView): HelixMode | null {
  const modeText = view.dom.querySelector(".cm-hx-status-panel > span")?.textContent?.trim();
  if (modeText !== "NOR" && modeText !== "SEL") {
    return null;
  }

  // When Helix is waiting for a second key (f, t, r, g, m, <space>, [, ]),
  // the minor indicator contains non-digit text — let codemirror-helix handle it.
  const minorText =
    view.dom.querySelector(".cm-hx-command-panel-flex > span:last-child")?.textContent?.trim() ?? "";
  if (minorText.length > 0 && !/^\d+$/.test(minorText)) {
    return null;
  }

  const parsedCount = minorText.length > 0 ? Number.parseInt(minorText, 10) : 1;
  return {
    kind: modeText,
    count: Number.isFinite(parsedCount) && parsedCount > 0 ? parsedCount : 1,
    hasCount: minorText.length > 0,
  };
}

function isWs(ch: string): boolean {
  return /\s/.test(ch);
}

function anchorCharIndex(range: SelectionRange, docLen: number): number {
  if (docLen === 0) {
    return 0;
  }
  if (range.empty) {
    return Math.min(range.anchor, docLen - 1);
  }
  return range.anchor < range.head
    ? range.anchor
    : Math.max(0, range.anchor - 1);
}

function extendSelection(anchorIdx: number, headIdx: number, docLen: number): SelectionRange {
  if (docLen === 0) {
    return EditorSelection.cursor(0);
  }
  const a = Math.max(0, Math.min(anchorIdx, docLen - 1));
  const h = Math.max(0, Math.min(headIdx, docLen - 1));
  if (h >= a) {
    return EditorSelection.range(a, h + 1);
  }
  return EditorSelection.range(a + 1, h);
}

function stepLongWordStart(doc: string, range: SelectionRange): SelectionRange {
  const len = doc.length;
  if (len === 0) {
    return EditorSelection.cursor(0);
  }

  const isForward = range.anchor <= range.head;
  let start = isForward ? range.from : range.head;
  if (isForward && range.to > range.from + 1) {
    start = range.to;
  }
  if (start >= len) {
    return EditorSelection.range(len - 1, len);
  }

  const scan = (fromPos: number): number => {
    let i = fromPos;
    while (i < len && !isWs(doc[i])) {
      i += 1;
    }
    while (i < len && isWs(doc[i])) {
      i += 1;
    }
    return i;
  };

  let end = scan(start);
  if (end === range.to && end < len) {
    start = end;
    end = scan(start);
  }
  return EditorSelection.range(start, Math.max(start + 1, Math.min(end, len)));
}

function stepLongWordEnd(doc: string, range: SelectionRange): SelectionRange {
  const len = doc.length;
  if (len === 0) {
    return EditorSelection.cursor(0);
  }

  const isForward = range.anchor <= range.head;
  let start = isForward ? range.from : range.head;
  if (isForward && range.to > range.from + 1) {
    start = range.to;
  }
  if (start >= len) {
    return EditorSelection.range(len - 1, len);
  }

  const scan = (fromPos: number): number => {
    let i = fromPos;
    while (i < len && isWs(doc[i])) {
      i += 1;
    }
    while (i < len && !isWs(doc[i])) {
      i += 1;
    }
    return i;
  };

  let end = scan(start);
  if (end === range.to && end < len) {
    start = end;
    end = scan(start);
  }
  if (end <= start) {
    return EditorSelection.range(len - 1, len);
  }
  return EditorSelection.range(start, Math.min(end, len));
}

function stepLongWordBack(doc: string, range: SelectionRange): SelectionRange {
  const len = doc.length;
  if (len === 0) {
    return EditorSelection.cursor(0);
  }

  const isBackward = range.anchor > range.head;
  const start = isBackward ? range.head : range.from;
  if (start <= 0) {
    return EditorSelection.range(0, 1);
  }

  let i = start;
  const startsAfterWs = isWs(doc[i - 1]);
  while (i > 0 && isWs(doc[i - 1])) {
    i -= 1;
  }
  while (i > 0 && !isWs(doc[i - 1])) {
    i -= 1;
  }

  const anchor = startsAfterWs ? start : Math.min(len, start + 1);
  if (anchor === i) {
    return EditorSelection.range(0, 1);
  }
  return EditorSelection.range(anchor, i);
}

function runLongWordMotion(
  view: EditorView,
  step: (doc: string, range: SelectionRange) => SelectionRange,
): boolean {
  const mode = readHelixMode(view);
  if (!mode) {
    return false;
  }

  const docText = view.state.doc.toString();
  const docLen = docText.length;

  const nextRanges = view.state.selection.ranges.map((origRange) => {
    const fixedAnchor = anchorCharIndex(origRange, docLen);
    let current = origRange;
    for (let k = 0; k < mode.count; k += 1) {
      current = step(docText, current);
    }

    if (mode.kind === "SEL") {
      const headIdx =
        current.empty
          ? current.head
          : current.anchor < current.head
            ? current.head - 1
            : current.head;
      return extendSelection(fixedAnchor, headIdx, docLen);
    }

    return current;
  });

  view.dispatch({
    selection: EditorSelection.create(nextRanges, view.state.selection.mainIndex),
    effects: mode.kind === "NOR" && mode.hasCount ? [resetMode] : [],
    scrollIntoView: true,
  });
  return true;
}

export function longWordMotions(): Extension {
  return keymap.of([
    { key: "W", run: (view) => runLongWordMotion(view, stepLongWordStart) },
    { key: "E", run: (view) => runLongWordMotion(view, stepLongWordEnd) },
    { key: "B", run: (view) => runLongWordMotion(view, stepLongWordBack) },
  ]);
}

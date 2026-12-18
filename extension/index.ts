import { randomBytes } from "node:crypto";
import { existsSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import type { ExtensionAPI } from "@earendil-works/pi-coding-agent";
import { Type } from "typebox";
import {
  type AnchorSide,
  type ChunkInput,
  type NewThreadInput,
  openBrowser,
  ProofServer,
  type ProposalInput,
  type ThreadReply,
} from "./server.ts";

const ProposalSchema = Type.Object(
  {
    kind: Type.Union([Type.Literal("patch"), Type.Literal("replace_chunk")], {
      description:
        "Use 'patch' for a surgical oldText -> newText edit on the chunk's current text, or 'replace_chunk' to replace the whole chunk.",
    }),
    oldText: Type.Optional(
      Type.String({
        description: "Exact text from the chunk's current content to replace (required for kind: 'patch')",
      }),
    ),
    newText: Type.Optional(
      Type.String({
        description: "Replacement text (required for kind: 'patch')",
      }),
    ),
    mode: Type.Optional(
      Type.Union([Type.Literal("diff"), Type.Literal("new")], {
        description: "Chunk mode for kind: 'replace_chunk' ('diff' uses before/after, 'new' uses content)",
      }),
    ),
    before: Type.Optional(
      Type.String({
        description: "Optional baseline text for kind: 'replace_chunk' with mode: 'diff'; omit to keep the chunk's existing baseline",
      }),
    ),
    after: Type.Optional(
      Type.String({
        description: "Updated text for kind: 'replace_chunk' with mode: 'diff'",
      }),
    ),
    content: Type.Optional(
      Type.String({
        description: "Full chunk text for kind: 'replace_chunk' with mode: 'new'",
      }),
    ),
  },
  { description: "Optional proposed code change the user can Accept or Reject inside this thread" },
);

const NewThreadSchema = Type.Object({
  chunkId: Type.String({ description: "Chunk ID to attach the new thread to" }),
  body: Type.String({ description: "Opening comment text (Markdown supported)" }),
  startLine: Type.Optional(
    Type.Integer({
      minimum: 1,
      description: "1-based start line within the chunk. Omit for a chunk-level thread.",
    }),
  ),
  endLine: Type.Optional(
    Type.Integer({
      minimum: 1,
      description: "Optional inclusive 1-based end line (defaults to startLine). Requires startLine.",
    }),
  ),
  side: Type.Optional(
    Type.Union([Type.Literal("new"), Type.Literal("old")], {
      description:
        "Line side for diff chunks: 'new' (default, lines in after/content) or 'old' (removed lines in before). Requires startLine.",
    }),
  ),
  proposal: Type.Optional(ProposalSchema),
});

function resolveDistDir(): string {
  const here = dirname(fileURLToPath(import.meta.url));
  return resolve(here, "..", "web", "dist");
}

function normalizeChunks(
  rawChunks: Array<{
    id?: string;
    title: string;
    language?: string;
    mode?: string;
    before?: string;
    after?: string;
    content?: string;
  }>,
): ChunkInput[] {
  const usedIds = new Set<string>();

  return rawChunks.map((chunk, index) => {
    const baseId = chunk.id && chunk.id.trim().length > 0 ? chunk.id.trim() : `chunk-${index + 1}`;
    let id = baseId;
    let suffix = 2;
    while (usedIds.has(id)) {
      id = `${baseId}-${suffix}`;
      suffix += 1;
    }
    usedIds.add(id);

    const isDiff =
      chunk.mode === "diff" ||
      (chunk.mode !== "new" && (chunk.before !== undefined || chunk.after !== undefined));

    if (isDiff) {
      return {
        id,
        title: chunk.title,
        ...(chunk.language ? { language: chunk.language } : {}),
        mode: "diff",
        before: chunk.before ?? "",
        after: chunk.after ?? "",
      };
    }

    return {
      id,
      title: chunk.title,
      ...(chunk.language ? { language: chunk.language } : {}),
      mode: "new",
      content: chunk.content ?? chunk.after ?? "",
    };
  });
}

function countLines(raw: string): number {
  const normalized = raw.replace(/\r\n/g, "\n").replace(/\r/g, "\n");
  if (normalized.length === 0) {
    return 0;
  }
  const trimmed = normalized.endsWith("\n") ? normalized.slice(0, -1) : normalized;
  return trimmed.split("\n").length;
}

function normalizeProposal(
  raw: {
    kind: "patch" | "replace_chunk";
    oldText?: string;
    newText?: string;
    mode?: "diff" | "new";
    before?: string;
    after?: string;
    content?: string;
  },
  contextLabel: string,
): ProposalInput {
  if (raw.kind === "patch") {
    if (typeof raw.oldText !== "string" || typeof raw.newText !== "string") {
      throw new Error(
        `Invalid patch proposal for ${contextLabel}: both oldText and newText are required.`,
      );
    }
    if (raw.oldText.length === 0) {
      throw new Error(
        `Invalid patch proposal for ${contextLabel}: oldText must be non-empty. Use kind 'replace_chunk' to replace an empty chunk.`,
      );
    }
    if (raw.oldText === raw.newText) {
      throw new Error(
        `Invalid patch proposal for ${contextLabel}: oldText and newText must differ.`,
      );
    }
    return {
      kind: "patch",
      oldText: raw.oldText,
      newText: raw.newText,
    };
  }

  if (raw.mode === undefined && raw.before !== undefined && raw.after === undefined && raw.content !== undefined) {
    throw new Error(
      `Ambiguous replace_chunk proposal for ${contextLabel}: specify mode 'diff' with after, or mode 'new' with content.`,
    );
  }

  const isDiff =
    raw.mode === "diff" ||
    (raw.mode !== "new" && (raw.before !== undefined || raw.after !== undefined));

  if (isDiff) {
    if (typeof raw.after !== "string") {
      throw new Error(
        `Invalid replace_chunk diff proposal for ${contextLabel}: after is required (before is optional; omit before to keep the current baseline).`,
      );
    }
    return {
      kind: "replace_chunk",
      mode: "diff",
      ...(raw.before !== undefined ? { before: raw.before } : {}),
      after: raw.after,
    };
  }

  const content = raw.content ?? raw.after;
  if (typeof content !== "string") {
    throw new Error(
      `Invalid replace_chunk new proposal for ${contextLabel}: provide content.`,
    );
  }
  return {
    kind: "replace_chunk",
    mode: "new",
    content,
  };
}

function normalizeNewThreads(
  rawComments: Array<{
    chunkId: string;
    body: string;
    startLine?: number;
    endLine?: number;
    side?: AnchorSide;
    proposal?: {
      kind: "patch" | "replace_chunk";
      oldText?: string;
      newText?: string;
      mode?: "diff" | "new";
      before?: string;
      after?: string;
      content?: string;
    };
  }>,
  chunks: ChunkInput[],
  checkBounds: boolean,
): NewThreadInput[] {
  const chunkMap = new Map(chunks.map((chunk) => [chunk.id, chunk]));
  const validChunkIds = chunks.map((chunk) => chunk.id).join(", ");

  return rawComments.map((comment, index) => {
    const label = `comment #${index + 1} (chunk '${comment.chunkId}')`;
    const chunk = chunkMap.get(comment.chunkId);
    if (!chunk) {
      throw new Error(
        `Invalid ${label}: unknown chunkId '${comment.chunkId}'. Valid chunk IDs: ${validChunkIds}.`,
      );
    }

    const body = comment.body.trim();
    if (body.length === 0) {
      throw new Error(`Invalid ${label}: body must be non-empty.`);
    }

    const proposal = comment.proposal ? normalizeProposal(comment.proposal, label) : undefined;

    if (comment.startLine === undefined) {
      if (comment.endLine !== undefined || comment.side !== undefined) {
        throw new Error(
          `Invalid ${label}: endLine and side require startLine. Omit all three for a chunk-level thread.`,
        );
      }
      return {
        chunkId: chunk.id,
        body,
        ...(proposal ? { proposal } : {}),
      };
    }

    if (!Number.isInteger(comment.startLine) || comment.startLine < 1) {
      throw new Error(`Invalid ${label}: startLine must be an integer >= 1.`);
    }

    const endLine = comment.endLine ?? comment.startLine;
    if (!Number.isInteger(endLine) || endLine < comment.startLine) {
      throw new Error(`Invalid ${label}: endLine must be an integer >= startLine.`);
    }

    const side: AnchorSide = comment.side ?? "new";
    if (side === "old" && chunk.mode !== "diff") {
      throw new Error(`Invalid ${label}: side 'old' is only valid on diff chunks.`);
    }

    if (checkBounds) {
      const targetText =
        side === "old"
          ? (chunk.before ?? "")
          : chunk.mode === "diff"
            ? (chunk.after ?? "")
            : (chunk.content ?? "");
      const maxLine = countLines(targetText);
      if (endLine > maxLine) {
        throw new Error(
          `Invalid ${label}: line range ${comment.startLine}-${endLine} exceeds chunk ${side} line count (${maxLine}).`,
        );
      }
    }

    return {
      chunkId: chunk.id,
      body,
      startLine: comment.startLine,
      endLine,
      side,
      ...(proposal ? { proposal } : {}),
    };
  });
}

export default function (pi: ExtensionAPI) {
  let activeServer: ProofServer | null = null;

  async function stopActiveServer(): Promise<void> {
    if (!activeServer) {
      return;
    }
    const server = activeServer;
    activeServer = null;
    await server.close();
  }

  pi.registerTool({
    name: "proof_open",
    label: "Open Proof Review",
    description:
      "Open an interactive browser review session displaying one or more diff or net-new code chunks so the user can leave inline comments and iterate with you.",
    promptSnippet:
      "Open an interactive browser review session with diff or net-new code chunks for inline commenting.",
    promptGuidelines: [
      "Proof is an isolated browser scratchpad for discussing and iterating on code or diff chunks before touching files on disk. Do not edit, write, or reconcile workspace files while a proof session is active — propose changes inline inside proof instead, and wait until the session finishes (proof-finish) before applying anything to existing files.",
      "Use proof_open when the user wants to review, comment on, or iterate on specific code or diff chunks in the browser.",
      "After calling proof_open, briefly tell the user the review is open and wait for them to click Agent Turn.",
    ],
    parameters: Type.Object({
      title: Type.Optional(Type.String({ description: "Short title for the review session" })),
      chunks: Type.Array(
        Type.Object({
          id: Type.Optional(Type.String({ description: "Optional stable chunk ID" })),
          title: Type.String({ description: "Section heading or file path for the chunk" }),
          language: Type.Optional(
            Type.String({
              description: "Optional syntax language (e.g. typescript, elm, python); inferred from title extension if omitted",
            }),
          ),
          mode: Type.Optional(
            Type.Union([Type.Literal("diff"), Type.Literal("new")], {
              description: "Whether to render as a red/green diff or net-new text",
            }),
          ),
          before: Type.Optional(Type.String({ description: "Original text for diff chunks" })),
          after: Type.Optional(Type.String({ description: "Updated text for diff chunks" })),
          content: Type.Optional(Type.String({ description: "Text content for net-new chunks" })),
        }),
        { minItems: 1, description: "One or more chunks to display in the review" },
      ),
      comments: Type.Optional(
        Type.Array(NewThreadSchema, {
          description:
            "Optional initial comments to pre-seed as proactive threads on specific chunks or line ranges",
        }),
      ),
    }),
    async execute(_toolCallId, params, _signal, _onUpdate, ctx) {
      const distDir = resolveDistDir();
      if (!existsSync(resolve(distDir, "elm.js"))) {
        throw new Error(
          `Proof web assets are not built at ${distDir}. Run 'just build' in the proof repo first.`,
        );
      }

      const title = params.title?.trim() || "Proof review";
      const chunks = normalizeChunks(params.chunks);
      const initialThreads =
        params.comments && params.comments.length > 0
          ? normalizeNewThreads(params.comments, chunks, true)
          : undefined;

      await stopActiveServer();

      const sessionId = `prf_${randomBytes(6).toString("hex")}`;

      const server = new ProofServer({
        sessionId,
        title,
        chunks,
        initialThreads,
        distDir,
        onAgentTurn(turn) {
          pi.sendMessage(
            {
              customType: "proof-turn",
              content: turn.prompt,
              display: true,
              details: { sessionId, threadIds: turn.threadIds },
            },
            {
              triggerTurn: true,
              deliverAs: "followUp",
            },
          );
        },
        onFinish(prompt) {
          if (activeServer === server) {
            activeServer = null;
          }
          ctx.ui.setStatus("proof", undefined);
          pi.sendMessage(
            {
              customType: "proof-finish",
              content: prompt,
              display: true,
              details: { sessionId },
            },
            {
              triggerTurn: true,
              deliverAs: "followUp",
            },
          );
        },
        onDiscard() {
          if (activeServer === server) {
            activeServer = null;
          }
          ctx.ui.setStatus("proof", undefined);
          ctx.ui.notify("Proof session discarded.", "info");
          pi.sendMessage(
            {
              customType: "proof-discard",
              content: `The user discarded proof review session "${title}" (${sessionId}). The review is closed; wait for the user's next instruction.`,
              display: true,
              details: { sessionId },
            },
            {
              triggerTurn: false,
              deliverAs: "nextTurn",
            },
          );
        },
      });

      const url = await server.start();
      activeServer = server;
      ctx.ui.setStatus("proof", `proof: ${url}`);
      openBrowser(url, (err) => {
        ctx.ui.notify(`Could not launch browser (${err.message}). Open ${url} manually.`, "warning");
      });

      const chunkSummary = chunks
        .map((chunk) => `- ${chunk.id}: ${chunk.title} (${chunk.mode})`)
        .join("\n");
      const seededNote =
        initialThreads && initialThreads.length > 0
          ? `\nSeeded ${initialThreads.length} initial comment thread(s).\n`
          : "";
      return {
        content: [
          {
            type: "text",
            text:
              `Opened proof session ${sessionId} at ${url}\n\n` +
              `Chunks:\n${chunkSummary}\n` +
              seededNote +
              `\nWait for the user to leave comments in the browser and click Agent Turn. Keep all iteration inside this proof scratchpad (via proof_respond proposals and proof_comment) and do not modify workspace files until the user finishes the session.`,
          },
        ],
        details: {
          sessionId,
          url,
          chunkIds: chunks.map((chunk) => chunk.id),
          seededCommentCount: initialThreads?.length ?? 0,
        },
      };
    },
  });

  pi.registerTool({
    name: "proof_respond",
    label: "Respond in Proof Review",
    description:
      "Post replies back into comment threads in the active proof browser review session.",
    promptSnippet: "Post replies into comment threads in the active proof browser review session.",
    promptGuidelines: [
      "When responding to a proof-turn message, call proof_respond with a reply for every pending threadId.",
      "While a proof session is open, keep all code edits as inline proposals inside proof (kind 'patch' with exact oldText and newText from the chunk's current content, or kind 'replace_chunk' with mode 'diff' or 'new') — do not edit workspace files on disk until the session finishes.",
    ],
    parameters: Type.Object({
      responses: Type.Array(
        Type.Object({
          threadId: Type.String({ description: "Thread ID from the proof turn message" }),
          body: Type.String({ description: "Reply text to append to the thread" }),
          proposal: Type.Optional(ProposalSchema),
        }),
        { minItems: 1, description: "Thread replies to send back to the browser" },
      ),
    }),
    async execute(_toolCallId, params) {
      if (!activeServer) {
        throw new Error("No active proof review session.");
      }

      const normalizedResponses: ThreadReply[] = params.responses.map((reply) => ({
        threadId: reply.threadId,
        body: reply.body,
        ...(reply.proposal
          ? { proposal: normalizeProposal(reply.proposal, `thread ${reply.threadId}`) }
          : {}),
      }));

      const { seq, unknownThreadIds } = activeServer.pushAgentResponse({
        responses: normalizedResponses,
      });

      const warning =
        unknownThreadIds.length > 0
          ? ` Warning: unknown threadId(s) not seen in any turn (${unknownThreadIds.join(", ")}) will not match a thread in the browser.`
          : "";

      return {
        content: [
          {
            type: "text",
            text: `Delivered ${params.responses.length} thread response(s) to proof session ${activeServer.sessionId} (event #${seq}).${warning}`,
          },
        ],
        details: {
          sessionId: activeServer.sessionId,
          seq,
          threadIds: params.responses.map((reply) => reply.threadId),
          unknownThreadIds,
        },
      };
    },
  });

  pi.registerTool({
    name: "proof_comment",
    label: "Comment in Proof Review",
    description:
      "Proactively start one or more new comment threads on chunks or line ranges in the active proof browser review session.",
    promptSnippet:
      "Start new proactive comment threads on chunks or line ranges in the active proof browser review session.",
    promptGuidelines: [
      "Use proof_comment to proactively start a new comment thread on a chunk or line range in the active proof review session (optionally with an inline proposal).",
      "Omit startLine/endLine/side for a chunk-level thread, or pass 1-based startLine (and optional endLine and side) to anchor to specific lines.",
    ],
    parameters: Type.Object({
      comments: Type.Array(NewThreadSchema, {
        minItems: 1,
        description: "One or more new comment threads to start in the browser",
      }),
    }),
    async execute(_toolCallId, params) {
      if (!activeServer) {
        throw new Error("No active proof review session.");
      }

      const threads = normalizeNewThreads(params.comments, activeServer.chunks, false);
      const { seq } = activeServer.pushAgentThreads({ threads });

      return {
        content: [
          {
            type: "text",
            text: `Posted ${threads.length} new comment thread(s) to proof session ${activeServer.sessionId} (event #${seq}).`,
          },
        ],
        details: {
          sessionId: activeServer.sessionId,
          seq,
          chunkIds: threads.map((t) => t.chunkId),
        },
      };
    },
  });

  pi.registerCommand("proof", {
    description: "Reopen the active proof review tab, or run '/proof close' to stop it",
    handler: async (args, ctx) => {
      if (!activeServer) {
        ctx.ui.notify("No active proof session.", "info");
        return;
      }

      if (args.trim() === "close") {
        await stopActiveServer();
        ctx.ui.setStatus("proof", undefined);
        ctx.ui.notify("Proof session closed.", "info");
        return;
      }

      const url = activeServer.url;
      openBrowser(url, (err) => {
        ctx.ui.notify(`Could not launch browser (${err.message}). Open ${url} manually.`, "warning");
      });
      ctx.ui.notify(`Opened ${url}`, "info");
    },
  });

  pi.on("agent_settled", async () => {
    if (activeServer && activeServer.status.state === "thinking") {
      activeServer.setAgentStatus("idle");
    }
  });

  pi.on("session_shutdown", async () => {
    await stopActiveServer();
  });
}

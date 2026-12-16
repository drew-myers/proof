import { randomBytes } from "node:crypto";
import { existsSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import type { ExtensionAPI } from "@earendil-works/pi-coding-agent";
import { Type } from "typebox";
import { type ChunkInput, openBrowser, ProofServer } from "./server.ts";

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
      mode: "new",
      content: chunk.content ?? chunk.after ?? "",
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
    }),
    async execute(_toolCallId, params, _signal, _onUpdate, ctx) {
      const distDir = resolveDistDir();
      if (!existsSync(resolve(distDir, "elm.js"))) {
        throw new Error(
          `Proof web assets are not built at ${distDir}. Run 'just build' in the proof repo first.`,
        );
      }

      await stopActiveServer();

      const sessionId = `prf_${randomBytes(6).toString("hex")}`;
      const title = params.title?.trim() || "Proof review";
      const chunks = normalizeChunks(params.chunks);

      const server = new ProofServer({
        sessionId,
        title,
        chunks,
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
      return {
        content: [
          {
            type: "text",
            text:
              `Opened proof session ${sessionId} at ${url}\n\n` +
              `Chunks:\n${chunkSummary}\n\n` +
              `Wait for the user to leave comments in the browser and click Agent Turn. When they do, reply to their threads using proof_respond.`,
          },
        ],
        details: { sessionId, url, chunkIds: chunks.map((chunk) => chunk.id) },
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
    ],
    parameters: Type.Object({
      responses: Type.Array(
        Type.Object({
          threadId: Type.String({ description: "Thread ID from the proof turn message" }),
          body: Type.String({ description: "Reply text to append to the thread" }),
        }),
        { minItems: 1, description: "Thread replies to send back to the browser" },
      ),
    }),
    async execute(_toolCallId, params) {
      if (!activeServer) {
        throw new Error("No active proof review session.");
      }

      const { seq, unknownThreadIds } = activeServer.pushAgentResponse({
        responses: params.responses,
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

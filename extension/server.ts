import { spawn } from "node:child_process";
import { readFile } from "node:fs/promises";
import { createServer, type IncomingMessage, type Server, type ServerResponse } from "node:http";
import { join, resolve } from "node:path";

export type ChunkMode = "diff" | "new";

export interface ChunkInput {
  id: string;
  title: string;
  language?: string;
  mode: ChunkMode;
  before?: string;
  after?: string;
  content?: string;
}

export interface AgentStatus {
  state: "idle" | "thinking";
}

export type ProposalInput =
  | {
      kind: "patch";
      oldText: string;
      newText: string;
    }
  | {
      kind: "replace_chunk";
      mode: ChunkMode;
      before?: string;
      after?: string;
      content?: string;
    };

export interface ThreadReply {
  threadId: string;
  body: string;
  proposal?: ProposalInput;
}

export interface AgentResponsePayload {
  responses: ThreadReply[];
}

export type AnchorSide = "new" | "old";

export interface NewThreadInput {
  chunkId: string;
  body: string;
  startLine?: number;
  endLine?: number;
  side?: AnchorSide;
  proposal?: ProposalInput;
}

export interface AgentThreadsPayload {
  threads: NewThreadInput[];
}

export type SessionEvent =
  | {
      seq: number;
      type: "agent_response";
      payload: AgentResponsePayload;
    }
  | {
      seq: number;
      type: "agent_threads";
      payload: AgentThreadsPayload;
    };

export interface AgentTurnRequest {
  prompt: string;
  threadIds: string[];
}

export interface ProofServerOptions {
  sessionId: string;
  title: string;
  chunks: ChunkInput[];
  initialThreads?: NewThreadInput[];
  distDir: string;
  onAgentTurn: (turn: AgentTurnRequest) => void;
  onFinish: (prompt: string) => void;
  onDiscard: () => void;
}

export function openBrowser(url: string, onError?: (err: Error) => void): void {
  const command = process.platform === "darwin" ? "open" : "xdg-open";
  const child = spawn(command, [url], {
    detached: true,
    stdio: "ignore",
  });
  child.on("error", (err) => {
    onError?.(err);
  });
  child.unref();
}

const STATIC_ASSETS: Record<string, { file: string; contentType: string }> = {
  "/": { file: "index.html", contentType: "text/html; charset=utf-8" },
  "/index.html": { file: "index.html", contentType: "text/html; charset=utf-8" },
  "/elm.js": { file: "elm.js", contentType: "application/javascript; charset=utf-8" },
  "/bridge.js": { file: "bridge.js", contentType: "application/javascript; charset=utf-8" },
  "/helix-editor.js": { file: "helix-editor.js", contentType: "application/javascript; charset=utf-8" },
  "/style.css": { file: "style.css", contentType: "text/css; charset=utf-8" },
  "/favicon.svg": { file: "favicon.svg", contentType: "image/svg+xml" },
};

export class ProofServer {
  readonly sessionId: string;
  readonly title: string;
  readonly chunks: ChunkInput[];
  private readonly distDir: string;
  private readonly onAgentTurn: (turn: AgentTurnRequest) => void;
  private readonly onFinish: (prompt: string) => void;
  private readonly onDiscard: () => void;
  private readonly server: Server;

  private agentStatus: AgentStatus = { state: "idle" };
  private readonly events: SessionEvent[] = [];
  private readonly knownThreadIds = new Set<string>();
  private nextSeq = 1;
  private listeningUrl = "";
  private finalized = false;

  constructor(options: ProofServerOptions) {
    this.sessionId = options.sessionId;
    this.title = options.title;
    this.chunks = options.chunks;
    this.distDir = resolve(options.distDir);
    this.onAgentTurn = options.onAgentTurn;
    this.onFinish = options.onFinish;
    this.onDiscard = options.onDiscard;
    this.server = createServer((req, res) => {
      void this.handleRequest(req, res);
    });
    if (options.initialThreads && options.initialThreads.length > 0) {
      this.pushAgentThreads({ threads: options.initialThreads });
    }
  }

  get url(): string {
    return this.listeningUrl;
  }

  get status(): AgentStatus {
    return this.agentStatus;
  }

  async start(): Promise<string> {
    await new Promise<void>((resolveStart, rejectStart) => {
      this.server.once("error", rejectStart);
      this.server.listen(0, "127.0.0.1", () => {
        this.server.off("error", rejectStart);
        resolveStart();
      });
    });

    const address = this.server.address();
    if (!address || typeof address === "string") {
      throw new Error("Failed to determine listening port for proof server");
    }

    this.listeningUrl = `http://127.0.0.1:${address.port}/?session=${encodeURIComponent(this.sessionId)}`;
    return this.listeningUrl;
  }

  setAgentStatus(state: "idle" | "thinking"): void {
    this.agentStatus = { state };
  }

  pushAgentResponse(payload: AgentResponsePayload): { seq: number; unknownThreadIds: string[] } {
    const unknownThreadIds =
      this.knownThreadIds.size > 0
        ? payload.responses
            .map((reply) => reply.threadId)
            .filter((id) => !this.knownThreadIds.has(id))
        : [];

    const seq = this.nextSeq++;
    this.events.push({
      seq,
      type: "agent_response",
      payload,
    });
    return { seq, unknownThreadIds };
  }

  pushAgentThreads(payload: AgentThreadsPayload): { seq: number } {
    const seq = this.nextSeq++;
    this.events.push({
      seq,
      type: "agent_threads",
      payload,
    });
    return { seq };
  }

  async close(): Promise<void> {
    await new Promise<void>((resolveClose) => {
      this.server.close(() => resolveClose());
    });
  }

  private closeAfterResponse(res: ServerResponse): void {
    let closed = false;
    const shutdown = () => {
      if (closed) {
        return;
      }
      closed = true;
      void this.close();
    };
    res.once("finish", shutdown);
    res.once("close", shutdown);
  }

  private async handleRequest(req: IncomingMessage, res: ServerResponse): Promise<void> {
    const method = req.method ?? "GET";
    const parsedUrl = new URL(req.url ?? "/", "http://127.0.0.1");
    const pathname = parsedUrl.pathname;

    try {
      if (method === "GET" && pathname === "/api/init") {
        sendJson(res, 200, {
          sessionId: this.sessionId,
          title: this.title,
          chunks: this.chunks,
          agentStatus: this.agentStatus,
          events: this.events,
        });
        return;
      }

      if (method === "GET" && pathname === "/api/status") {
        const afterParam = parsedUrl.searchParams.get("after");
        const afterSeq = afterParam ? Number.parseInt(afterParam, 10) : 0;
        const threshold = Number.isNaN(afterSeq) ? 0 : afterSeq;
        const pending = this.events.filter((event) => event.seq > threshold);
        sendJson(res, 200, {
          agentStatus: this.agentStatus,
          events: pending,
        });
        return;
      }

      if (method === "POST" && pathname === "/api/agent-turn") {
        const body = await readJsonBody(req);
        if (!body || typeof body.prompt !== "string" || body.prompt.trim().length === 0) {
          sendJson(res, 400, { error: "Missing non-empty prompt" });
          return;
        }
        if (this.finalized) {
          sendJson(res, 409, { error: "Proof session is already closed" });
          return;
        }
        if (this.agentStatus.state === "thinking") {
          sendJson(res, 409, { error: "An agent turn is already in progress" });
          return;
        }
        const threadIds = Array.isArray(body.threadIds)
          ? body.threadIds.filter((id): id is string => typeof id === "string")
          : [];
        this.onAgentTurn({ prompt: body.prompt, threadIds });
        for (const id of threadIds) {
          this.knownThreadIds.add(id);
        }
        this.agentStatus = { state: "thinking" };
        sendJson(res, 200, { ok: true });
        return;
      }

      if (method === "POST" && pathname === "/api/finish") {
        const body = await readJsonBody(req);
        if (!body || typeof body.prompt !== "string" || body.prompt.trim().length === 0) {
          sendJson(res, 400, { error: "Missing non-empty prompt" });
          return;
        }
        if (this.finalized) {
          sendJson(res, 409, { error: "Proof session is already closed" });
          return;
        }
        if (this.agentStatus.state === "thinking") {
          sendJson(res, 409, { error: "Cannot finish while an agent turn is in progress" });
          return;
        }
        this.onFinish(body.prompt);
        this.finalized = true;
        this.closeAfterResponse(res);
        sendJson(res, 200, { ok: true });
        return;
      }

      if (method === "POST" && pathname === "/api/discard") {
        if (this.finalized) {
          sendJson(res, 409, { error: "Proof session is already closed" });
          return;
        }
        if (this.agentStatus.state === "thinking") {
          sendJson(res, 409, { error: "Cannot discard while an agent turn is in progress" });
          return;
        }
        this.onDiscard();
        this.finalized = true;
        this.closeAfterResponse(res);
        sendJson(res, 200, { ok: true });
        return;
      }

      if (method === "GET") {
        await this.serveStatic(pathname, res);
        return;
      }

      sendJson(res, 404, { error: "Not found" });
    } catch (error) {
      if (error instanceof BadRequestError) {
        sendJson(res, error.statusCode, { error: error.message });
        return;
      }
      const message = error instanceof Error ? error.message : String(error);
      sendJson(res, 500, { error: message });
    }
  }

  private async serveStatic(pathname: string, res: ServerResponse): Promise<void> {
    const asset = STATIC_ASSETS[pathname];
    if (!asset) {
      sendJson(res, 404, { error: `Not found: ${pathname}` });
      return;
    }

    try {
      const data = await readFile(join(this.distDir, asset.file));
      res.writeHead(200, {
        "Content-Type": asset.contentType,
        "Cache-Control": "no-store",
      });
      res.end(data);
    } catch {
      sendJson(res, 404, { error: `Asset not found: ${asset.file}. Run 'just build' first.` });
    }
  }
}

class BadRequestError extends Error {
  readonly statusCode: number;

  constructor(message: string, statusCode = 400) {
    super(message);
    this.statusCode = statusCode;
  }
}

function sendJson(res: ServerResponse, statusCode: number, body: unknown): void {
  res.writeHead(statusCode, {
    "Content-Type": "application/json; charset=utf-8",
    "Cache-Control": "no-store",
  });
  res.end(JSON.stringify(body));
}

async function readJsonBody(req: IncomingMessage): Promise<Record<string, unknown>> {
  const maxBytes = 10 * 1024 * 1024;
  const chunks: Buffer[] = [];
  let total = 0;

  for await (const chunk of req) {
    const buf = typeof chunk === "string" ? Buffer.from(chunk) : chunk;
    total += buf.length;
    if (total > maxBytes) {
      throw new BadRequestError("Request body too large", 413);
    }
    chunks.push(buf);
  }

  const raw = Buffer.concat(chunks).toString("utf8");
  if (raw.length === 0) {
    return {};
  }

  try {
    const parsed: unknown = JSON.parse(raw);
    if (typeof parsed !== "object" || parsed === null || Array.isArray(parsed)) {
      throw new BadRequestError("Expected JSON object");
    }
    return parsed as Record<string, unknown>;
  } catch (err) {
    if (err instanceof BadRequestError) {
      throw err;
    }
    throw new BadRequestError("Malformed JSON body");
  }
}

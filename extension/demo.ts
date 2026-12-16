import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { openBrowser, ProofServer } from "./server.ts";

const here = dirname(fileURLToPath(import.meta.url));
const distDir = resolve(here, "..", "web", "dist");

const server = new ProofServer({
  sessionId: "prf_demo",
  title: "Auth middleware refactor (demo)",
  distDir,
  chunks: [
    {
      id: "chunk-1",
      title: "src/middleware/auth.ts",
      mode: "diff",
      before: [
        "import type { Request, Response, NextFunction } from 'express';",
        "import { verifyToken } from '../lib/jwt';",
        "",
        "export function requireAuth(req: Request, res: Response, next: NextFunction) {",
        "  const header = req.headers.authorization;",
        "  if (!header) {",
        "    res.status(403).json({ error: 'Forbidden' });",
        "    return;",
        "  }",
        "",
        "  const token = header.replace('Bearer ', '');",
        "  try {",
        "    req.user = verifyToken(token);",
        "    next();",
        "  } catch {",
        "    res.status(403).json({ error: 'Invalid token' });",
        "  }",
        "}",
      ].join("\n"),
      after: [
        "import type { Request, Response, NextFunction } from 'express';",
        "import { TokenExpiredError, verifyToken } from '../lib/jwt';",
        "",
        "export function requireAuth(req: Request, res: Response, next: NextFunction) {",
        "  const header = req.headers.authorization;",
        "  if (!header || !header.startsWith('Bearer ')) {",
        "    res.status(401).json({ error: 'Missing bearer token' });",
        "    return;",
        "  }",
        "",
        "  const token = header.slice('Bearer '.length).trim();",
        "  try {",
        "    req.user = verifyToken(token);",
        "    next();",
        "  } catch (err) {",
        "    if (err instanceof TokenExpiredError) {",
        "      res.status(401).json({ error: 'Token expired' });",
        "      return;",
        "    }",
        "    res.status(401).json({ error: 'Invalid token' });",
        "  }",
        "}",
      ].join("\n"),
    },
    {
      id: "chunk-2",
      title: "src/lib/errors.ts",
      mode: "new",
      content: [
        "export class AuthError extends Error {",
        "  readonly statusCode: number;",
        "",
        "  constructor(message: string, statusCode = 401) {",
        "    super(message);",
        "    this.name = 'AuthError';",
        "    this.statusCode = statusCode;",
        "  }",
        "}",
      ].join("\n"),
    },
  ],
  onAgentTurn({ prompt, threadIds }) {
    console.log(
      "\n--- Agent turn prompt received ---\n" + prompt + "\n----------------------------------\n",
    );
    setTimeout(() => {
      server.pushAgentResponse({
        responses: threadIds.map((threadId, idx) => ({
          threadId,
          body: `Good catch on \`${threadId}\` — checking for an empty token right after \`trim()\` makes sense. Here is a proposed patch you can accept inline.`,
          ...(idx === 0
            ? {
                proposal: {
                  kind: "patch" as const,
                  oldText: "  const token = header.slice('Bearer '.length).trim();\n  try {",
                  newText: [
                    "  const token = header.slice('Bearer '.length).trim();",
                    "  if (!token) {",
                    "    res.status(401).json({ error: 'Empty bearer token' });",
                    "    return;",
                    "  }",
                    "  try {",
                  ].join("\n"),
                },
              }
            : {}),
        })),
      });
      server.setAgentStatus("idle");
    }, 1000);
  },
  onFinish(prompt) {
    console.log("\n--- Proof finalized ---\n" + prompt + "\n-----------------------\n");
  },
  onDiscard() {
    console.log("\n--- Proof discarded ---\n");
  },
});

const url = await server.start();
console.log(`Proof demo running at ${url} (Ctrl+C to stop)`);

if (process.env.NO_OPEN !== "1") {
  openBrowser(url, (err) => {
    console.error(`Could not launch browser: ${err.message}`);
  });
}

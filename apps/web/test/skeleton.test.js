import { afterAll, beforeAll, describe, expect, it } from "vitest";
import { spawn } from "node:child_process";
import crypto from "node:crypto";
import fs from "node:fs";
import http from "node:http";
import net from "node:net";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { createRpcTestClient } from "vite-plugin-purescript-start/testing";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const appRoot = path.resolve(__dirname, "..");
const repoRoot = path.resolve(appRoot, "../..");
const vercelOutputDir = path.join(appRoot, ".vercel/output");
const serverFuncDir = path.join(vercelOutputDir, "functions/__server.func");

let sqldProc;
let sqldDir;
let sqldUrl;
let serverHandler;
let catalogueRpcChunk;

function getFreePort() {
  return new Promise((resolve, reject) => {
    const server = net.createServer();
    server.listen(0, "127.0.0.1", () => {
      const addr = server.address();
      server.close(() => resolve(addr.port));
    });
    server.on("error", reject);
  });
}

async function waitForHealth(url) {
  for (let i = 0; i < 60; i++) {
    try {
      const res = await fetch(`${url}/health`);
      if (res.ok) return;
    } catch {
      // retry until sqld is ready
    }
    await new Promise((r) => setTimeout(r, 100));
  }
  throw new Error(`sqld at ${url} did not become healthy`);
}

function startMockVercelApi() {
  const received = [];
  const server = http.createServer((req, res) => {
    const chunks = [];
    req.on("data", (c) => chunks.push(c));
    req.on("end", () => {
      const bodyText = Buffer.concat(chunks).toString("utf8");
      received.push({
        method: req.method,
        url: req.url,
        authorization: req.headers.authorization,
        contentType: req.headers["content-type"],
        body: bodyText ? JSON.parse(bodyText) : null,
      });
      res.writeHead(200, { "content-type": "application/json" });
      res.end(JSON.stringify({ invalidated: true }));
    });
  });

  return new Promise((resolve, reject) => {
    server.listen(0, "127.0.0.1", () => {
      const { port } = server.address();
      resolve({
        url: `http://127.0.0.1:${port}`,
        received,
        close: () => new Promise((r) => server.close(r)),
      });
    });
    server.on("error", reject);
  });
}

beforeAll(async () => {
  if (!fs.existsSync(path.join(serverFuncDir, "index.mjs"))) {
    throw new Error("Missing .vercel/output build. Run `pnpm --filter @morevi/web build` first.");
  }

  // Start an isolated local sqld instance unless TURSO_DATABASE_URL is already provided.
  if (process.env.TURSO_DATABASE_URL) {
    sqldUrl = process.env.TURSO_DATABASE_URL;
  } else {
    sqldDir = fs.mkdtempSync(path.join(os.tmpdir(), "morevi-web-sqld-"));
    const port = await getFreePort();
    const sqldBin = path.join(repoRoot, ".tools/bin/sqld");
    sqldProc = spawn(sqldBin, ["--db-path", sqldDir, "--http-listen-addr", `127.0.0.1:${port}`], {
      stdio: "ignore",
    });
    sqldUrl = `http://127.0.0.1:${port}`;
    await waitForHealth(sqldUrl);
    process.env.TURSO_DATABASE_URL = sqldUrl;
    process.env.TURSO_AUTH_TOKEN = "";
  }

  process.env.CRON_SECRET = "test-cron-secret-phase0b";
  process.env.WEBHOOK_SECRET = "test-webhook-secret-phase0b";

  const mod = await import(path.join(serverFuncDir, "index.mjs"));
  serverHandler = mod.default;

  const ssrDir = path.join(serverFuncDir, "_ssr");
  const catFile = fs
    .readdirSync(ssrDir)
    .find((f) => f.startsWith("Functions.Catalogue-") && f.endsWith(".mjs"));
  if (!catFile) throw new Error("Could not find Functions.Catalogue server chunk");
  catalogueRpcChunk = await import(path.join(ssrDir, catFile));
});

afterAll(async () => {
  if (sqldProc) {
    sqldProc.kill("SIGTERM");
    await new Promise((r) => sqldProc.once("exit", r));
  }
  if (sqldDir) {
    fs.rmSync(sqldDir, { recursive: true, force: true });
  }
});

describe("Phase 0b Vercel output & bundle isolation", () => {
  it("targets Vercel region dub1 (Dublin) and schedules /api/cron", () => {
    const vcConfig = JSON.parse(fs.readFileSync(path.join(serverFuncDir, ".vc-config.json"), "utf8"));
    expect(vcConfig.regions).toEqual(["dub1"]);
    expect(vcConfig.runtime).toBe("nodejs26.x");

    const buildConfig = JSON.parse(fs.readFileSync(path.join(vercelOutputDir, "config.json"), "utf8"));
    expect(buildConfig.crons).toEqual([{ path: "/api/cron", schedule: "0 0 * * *" }]);

    expect(fs.existsSync(path.join(serverFuncDir, "node_modules/sharp/package.json"))).toBe(true);
  });

  it("leaks zero server, Turso driver, sharp, or secret code into browser bundles", () => {
    const assetsDir = path.join(vercelOutputDir, "static/assets");
    const jsFiles = fs.readdirSync(assetsDir).filter((f) => f.endsWith(".js"));
    expect(jsFiles.length).toBeGreaterThan(0);

    const forbidden = [
      "@tursodatabase/serverless",
      "Turso.Server",
      "Server.Database",
      "Server.Cache",
      "Server.Crypto",
      "Server.Vercel",
      "Server.Image",
      "TanStack.Start.Server",
      "@tanstack/react-start/server",
      "@vercel/functions",
      "CRON_SECRET",
      "TURSO_AUTH_TOKEN",
      "TURSO_DATABASE_URL",
      "VERCEL_API_TOKEN",
      "node:crypto",
      "node:buffer",
    ];

    for (const file of jsFiles) {
      const code = fs.readFileSync(path.join(assetsDir, file), "utf8");
      for (const token of forbidden) {
        expect(code, `Found forbidden server token "${token}" in ${file}`).not.toContain(token);
      }
    }
  });
});

describe("Phase 0b Turso verification (FTS5 + PRAGMA foreign_keys)", () => {
  it("guards POST /api/turso-check with CRON_SECRET and verifies foreign keys + FTS5", async () => {
    const unauth = await serverHandler.fetch(new Request("http://localhost:3000/api/turso-check", { method: "POST" }));
    expect(unauth.status).toBe(401);

    const res = await serverHandler.fetch(
      new Request("http://localhost:3000/api/turso-check", {
        method: "POST",
        headers: { authorization: "Bearer test-cron-secret-phase0b" },
      })
    );
    expect(res.status).toBe(200);
    const body = await res.json();
    expect(body).toEqual({
      foreignKeysPragma: 1,
      foreignKeyEnforced: true,
      ftsDiacriticsMatched: true,
      ftsGeorgianMatched: true,
      seededCount: 2,
      ok: true,
    });

    const getRes = await serverHandler.fetch(new Request("http://localhost:3000/api/turso-check"));
    expect(getRes.status).toBe(200);
    expect(await getRes.json()).toEqual({
      foreignKeysPragma: 1,
      recordCount: 2,
      ftsMatchesBjork: true,
      ftsMatchesGeorgian: true,
    });
  });
});

describe("Phase 0b bilingual cached pages, GET server functions, and 404s", () => {
  it("renders Georgian at / and English at /en from one route tree with CDN cache headers and no cookies", async () => {
    const kaRes = await serverHandler.fetch(
      new Request("http://localhost:3000/", {
        headers: { cookie: "session=must-never-be-read" },
      })
    );
    expect(kaRes.status).toBe(200);
    expect(kaRes.headers.get("vercel-cdn-cache-control")).toBe(
      "public, s-maxage=3600, stale-while-revalidate=86400"
    );
    expect(kaRes.headers.get("cache-control")).toBe("public, max-age=0, must-revalidate");
    expect(kaRes.headers.get("vercel-cache-tag")).toBe("catalogue");
    expect(kaRes.headers.get("set-cookie")).toBeNull();

    const kaHtml = await kaRes.text();
    expect(kaHtml).toContain('lang="ka"');
    expect(kaHtml).toContain("მორევი");
    expect(kaHtml).toContain("კატალოგი");
    expect(kaHtml).toContain("Björk — Homogenic");
    expect(kaHtml).toContain("ქართული ფირფიტა");
    expect(kaHtml).toContain('href="/en"');
    expect(kaHtml).toContain('hrefLang="ka"');
    expect(kaHtml).toContain('hrefLang="en"');
    expect(kaHtml).toContain('hrefLang="x-default"');

    const enRes = await serverHandler.fetch(new Request("http://localhost:3000/en"));
    expect(enRes.status).toBe(200);
    expect(enRes.headers.get("vercel-cache-tag")).toBe("catalogue");
    const enHtml = await enRes.text();
    expect(enHtml).toContain('lang="en"');
    expect(enHtml).toContain("Morevi");
    expect(enHtml).toContain("Catalogue");
    expect(enHtml).toContain("Björk — Homogenic");
    expect(enHtml).toContain('href="/"');

    // Default locale code (/ka) must 404.
    const kaPrefix = await serverHandler.fetch(new Request("http://localhost:3000/ka"));
    expect(kaPrefix.status).toBe(404);
  });

  it("renders /records/$slug in both languages with product + catalogue cache tags", async () => {
    const kaRes = await serverHandler.fetch(new Request("http://localhost:3000/records/bjork-homogenic"));
    expect(kaRes.status).toBe(200);
    expect(kaRes.headers.get("vercel-cdn-cache-control")).toBe(
      "public, s-maxage=3600, stale-while-revalidate=86400"
    );
    expect(kaRes.headers.get("cache-control")).toBe("public, max-age=0, must-revalidate");
    expect(kaRes.headers.get("vercel-cache-tag")).toBe("product:bjork-homogenic,catalogue");
    const kaHtml = await kaRes.text();
    expect(kaHtml).toContain("1997 წლის ისლანდიური ელექტრონიკის კლასიკა");

    const enRes = await serverHandler.fetch(new Request("http://localhost:3000/en/records/bjork-homogenic"));
    expect(enRes.status).toBe(200);
    expect(enRes.headers.get("vercel-cache-tag")).toBe("product:bjork-homogenic,catalogue");
    const enHtml = await enRes.text();
    expect(enHtml).toContain("1997 Icelandic electronic classic on 180g vinyl.");
  });

  it("propagates CDN cache headers on direct GET server function calls and omits them on DB errors", async () => {
    const handlerObj = catalogueRpcChunk.getCatalogue_createServerFn_handler;
    const rpcPath = typeof handlerObj === "string" ? handlerObj : handlerObj.url;
    expect(rpcPath).toMatch(/^\/_serverFn\//);

    // Direct GET HTTP call to the server function itself
    const directRes = await serverHandler.fetch(
      new Request(`http://localhost:3000${rpcPath}`, {
        method: "GET",
        headers: {
          "x-tsr-serverfn": "true",
          accept: "application/json",
          origin: "http://localhost:3000",
          "sec-fetch-site": "same-origin",
        },
      })
    );
    expect(directRes.status).toBe(200);
    expect(directRes.headers.get("vercel-cdn-cache-control")).toBe(
      "public, s-maxage=3600, stale-while-revalidate=86400"
    );
    expect(directRes.headers.get("cache-control")).toBe("public, max-age=0, must-revalidate");
    expect(directRes.headers.get("vercel-cache-tag")).toBe("catalogue");

    // Also verify decoded data via createRpcTestClient
    const rpcClient = await createRpcTestClient(serverHandler, handlerObj, "GET");
    const items = await rpcClient();
    expect(items.length).toBe(2);

    // Simulate DB outage: cache headers must NOT be emitted when data fails (neither on RPC nor SSR)
    const prevUrl = process.env.TURSO_DATABASE_URL;
    process.env.TURSO_DATABASE_URL = "http://127.0.0.1:1";
    try {
      await expect(rpcClient()).rejects.toThrow();
      const errRes = await serverHandler.fetch(
        new Request(`http://localhost:3000${rpcPath}`, {
          method: "GET",
          headers: {
            "x-tsr-serverfn": "true",
            accept: "application/json",
            origin: "http://localhost:3000",
            "sec-fetch-site": "same-origin",
          },
        })
      );
      expect(errRes.headers.get("vercel-cache-tag")).toBeNull();
      expect(errRes.headers.get("vercel-cdn-cache-control")).toBeNull();
      expect(errRes.headers.get("cache-control") ?? "").not.toContain("public");

      const errPage = await serverHandler.fetch(new Request("http://localhost:3000/"));
      expect(errPage.status).toBe(500);
      expect(errPage.headers.get("vercel-cache-tag")).toBeNull();
      expect(errPage.headers.get("vercel-cdn-cache-control")).toBeNull();
    } finally {
      process.env.TURSO_DATABASE_URL = prevUrl;
    }
  });

  it("returns HTTP 404 with short TTL and catalogue tag for missing records", async () => {
    const res = await serverHandler.fetch(new Request("http://localhost:3000/records/does-not-exist"));
    expect(res.status).toBe(404);
    expect(res.headers.get("vercel-cdn-cache-control")).toBe(
      "public, s-maxage=60, stale-while-revalidate=300"
    );
    expect(res.headers.get("cache-control")).toBe("public, max-age=0, must-revalidate");
    expect(res.headers.get("vercel-cache-tag")).toBe("catalogue");
    const html = await res.text();
    expect(html).toContain("404 — ვერ მოიძებნა");

    const enRes = await serverHandler.fetch(new Request("http://localhost:3000/en/records/does-not-exist"));
    expect(enRes.status).toBe(404);
    expect(await enRes.text()).toContain("404 — Not Found");
  });
});

describe("Phase 0b raw-body webhook, cron + waitUntil + tag invalidation, and sharp", () => {
  it("reads exact raw bytes in /api/webhook without JSON parsing and verifies HMAC", async () => {
    // Deliberately non-canonical formatting + Georgian UTF-8 + trailing spaces/newline
    const rawPayload = Buffer.from('{  "z" : 1 , "note": "ფირფიტა" }   \n', "utf8");
    const expectedSha = crypto.createHash("sha256").update(rawPayload).digest("hex");
    const validHmac = crypto.createHmac("sha256", "test-webhook-secret-phase0b").update(rawPayload).digest("hex");

    const badSig = await serverHandler.fetch(
      new Request("http://localhost:3000/api/webhook", {
        method: "POST",
        headers: { "content-type": "application/json", "x-webhook-signature": "deadbeef" },
        body: rawPayload,
      })
    );
    expect(badSig.status).toBe(401);
    expect(await badSig.json()).toEqual({
      ok: false,
      byteLength: rawPayload.byteLength,
      sha256: expectedSha,
      signatureVerified: false,
    });

    const goodSig = await serverHandler.fetch(
      new Request("http://localhost:3000/api/webhook", {
        method: "POST",
        headers: { "content-type": "application/json", "x-webhook-signature": validHmac },
        body: rawPayload,
      })
    );
    expect(goodSig.status).toBe(202);
    expect(await goodSig.json()).toEqual({
      ok: true,
      byteLength: rawPayload.byteLength,
      sha256: expectedSha,
      signatureVerified: true,
    });
  });

  it("guards /api/cron with CRON_SECRET, runs waitUntil post-response work, and calls /v1/edge-cache/invalidate-by-tags", async () => {
    const noAuth = await serverHandler.fetch(new Request("http://localhost:3000/api/cron"));
    expect(noAuth.status).toBe(401);

    const wrongAuth = await serverHandler.fetch(
      new Request("http://localhost:3000/api/cron", {
        headers: { authorization: "Bearer wrong-secret" },
      })
    );
    expect(wrongAuth.status).toBe(401);

    const mockApi = await startMockVercelApi();
    process.env.VERCEL_API_BASE_URL = mockApi.url;
    process.env.VERCEL_API_TOKEN = "mock-vercel-token";
    process.env.VERCEL_PROJECT_ID = "prj_morevi_test";
    process.env.VERCEL_TEAM_ID = "team_morevi";

    const waitUntilPromises = [];
    const reqCtxSymbol = Symbol.for("@vercel/request-context");
    const prevCtx = globalThis[reqCtxSymbol];
    globalThis[reqCtxSymbol] = {
      get: () => ({
        waitUntil: (p) => waitUntilPromises.push(p),
      }),
    };

    try {
      const res = await serverHandler.fetch(
        new Request(
          "http://localhost:3000/api/cron?note=phase0b-smoke&invalidate=catalogue,record-bjork-homogenic",
          {
            method: "GET",
            headers: { authorization: "Bearer test-cron-secret-phase0b" },
          }
        )
      );
      expect(res.status).toBe(200);
      const body = await res.json();
      expect(body.ok).toBe(true);
      expect(body.waitUntilScheduled).toBe(true);
      expect(body.invalidation).toEqual({
        ok: true,
        status: 200,
        tags: ["catalogue", "record-bjork-homogenic"],
        skipped: false,
        detail: '{"invalidated":true}',
      });

      expect(mockApi.received).toHaveLength(1);
      expect(mockApi.received[0]).toEqual({
        method: "POST",
        url: "/v1/edge-cache/invalidate-by-tags?projectIdOrName=prj_morevi_test&teamId=team_morevi",
        authorization: "Bearer mock-vercel-token",
        contentType: "application/json",
        body: {
          tags: ["catalogue", "record-bjork-homogenic"],
          target: "production",
        },
      });

      // Verify >16 tags are chunked into batches of <=16 per Vercel's bulk invalidation limit
      mockApi.received.length = 0;
      const manyTags = Array.from({ length: 18 }, (_, i) => `tag-${i + 1}`);
      const chunkRes = await serverHandler.fetch(
        new Request(
          `http://localhost:3000/api/cron?inspect=1&invalidate=${manyTags.join(",")}`,
          {
            method: "GET",
            headers: { authorization: "Bearer test-cron-secret-phase0b" },
          }
        )
      );
      expect(chunkRes.status).toBe(200);
      const chunkBody = await chunkRes.json();
      expect(chunkBody.invalidation.ok).toBe(true);
      expect(chunkBody.invalidation.tags).toHaveLength(18);
      expect(mockApi.received).toHaveLength(2);
      expect(mockApi.received[0].body.tags).toHaveLength(16);
      expect(mockApi.received[1].body.tags).toHaveLength(2);

      // Verify network errors from Vercel invalidation API return { ok: false } instead of throwing 500
      process.env.VERCEL_API_BASE_URL = "http://127.0.0.1:1";
      const netErrRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/cron?inspect=1&invalidate=catalogue", {
          method: "GET",
          headers: { authorization: "Bearer test-cron-secret-phase0b" },
        })
      );
      expect(netErrRes.status).toBe(200);
      const netErrBody = await netErrRes.json();
      expect(netErrBody.invalidation.ok).toBe(false);
      expect(netErrBody.invalidation.status).toBe(0);
      expect(netErrBody.invalidation.skipped).toBe(false);

      // Verify waitUntil captured the background Promise and persisted its work to Turso
      expect(waitUntilPromises).toHaveLength(1);
      await Promise.all(waitUntilPromises);

      const inspectRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/cron?inspect=1", {
          headers: { authorization: "Bearer test-cron-secret-phase0b" },
        })
      );
      expect(inspectRes.status).toBe(200);
      const inspectBody = await inspectRes.json();
      expect(inspectBody.recentRuns.some((r) => r.note === "waitUntil:phase0b-smoke")).toBe(true);
    } finally {
      globalThis[reqCtxSymbol] = prevCtx;
      delete process.env.VERCEL_API_BASE_URL;
      delete process.env.VERCEL_API_TOKEN;
      delete process.env.VERCEL_PROJECT_ID;
      delete process.env.VERCEL_TEAM_ID;
      await mockApi.close();
    }
  });

  it("resizes an image to 32x32 WebP via sharp inside the Nitro Vercel bundle", async () => {
    const res = await serverHandler.fetch(new Request("http://localhost:3000/api/image-check"));
    expect(res.status).toBe(200);
    const body = await res.json();
    expect(body.ok).toBe(true);
    expect(body.width).toBe(32);
    expect(body.height).toBe(32);
    expect(body.format).toBe("webp");
    expect(body.byteLength).toBeGreaterThan(0);
    expect(body.channels).toBe(4);
    expect(typeof body.sharpVersion).toBe("string");
    expect(body.sharpVersion.length).toBeGreaterThan(0);
  });
});

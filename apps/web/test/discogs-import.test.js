import { afterAll, beforeAll, describe, expect, it } from "vitest";
import { execFileSync, spawn } from "node:child_process";
import fs from "node:fs";
import http from "node:http";
import net from "node:net";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { connect as tursoConnect } from "@tursodatabase/serverless";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const appRoot = path.resolve(__dirname, "..");
const repoRoot = path.resolve(appRoot, "../..");
const vercelOutputDir = path.join(appRoot, ".vercel/output");
const serverFuncDir = path.join(vercelOutputDir, "functions/__server.func");

let serverHandler;
let mockDiscogs;
let mockVercel;

async function getFreePort() {
  return new Promise((resolve, reject) => {
    const srv = net.createServer();
    srv.listen(0, "127.0.0.1", () => {
      const addr = srv.address();
      srv.close(() => resolve(addr.port));
    });
    srv.on("error", reject);
  });
}

async function waitForPort(port, timeoutMs = 5000) {
  const start = Date.now();
  while (Date.now() - start < timeoutMs) {
    try {
      await new Promise((resolve, reject) => {
        const sock = net.createConnection({ host: "127.0.0.1", port }, () => {
          sock.end();
          resolve();
        });
        sock.on("error", reject);
      });
      return;
    } catch {
      await new Promise((r) => setTimeout(r, 50));
    }
  }
  throw new Error(`Timed out waiting for sqld on port ${port}`);
}

function startMockDiscogsServer() {
  const state = {
    requests: [],
    rateLimitRemaining: 50,
    rateLimitNextOnce: false,
  };

  const page1 = (baseUrl) => ({
    pagination: { page: 1, pages: 2, per_page: 2, items: 3 },
    releases: [
      {
        id: 101,
        instance_id: 9001,
        folder_id: 7,
        date_added: "2026-01-10T10:00:00Z",
        basic_information: {
          id: 101,
          title: "Homogenic",
          year: 1997,
          thumb: `${baseUrl}/images/101-thumb.jpg`,
          cover_image: `${baseUrl}/images/101-cover.jpg`,
          artists: [{ name: "Björk (2)", anv: "", join: "" }],
          labels: [{ name: "One Little Indian (3)", catno: "TPLP71" }],
          formats: [{ name: "Vinyl", qty: "1", text: "180g", descriptions: ["LP", "Album"] }],
          genres: ["Electronic"],
          styles: ["IDM", "Leftfield"],
        },
        notes: [
          { field_id: 1, value: "Near Mint (NM or M-)" },
          { field_id: 3, value: "80" },
        ],
      },
      {
        id: 102,
        instance_id: 9002,
        folder_id: 7,
        date_added: "2026-01-11T10:00:00Z",
        basic_information: {
          id: 102,
          title: "Selected Ambient Works 85-92",
          year: 1992,
          thumb: `${baseUrl}/images/102-thumb.jpg`,
          cover_image: `${baseUrl}/images/102-cover.jpg`,
          artists: [{ name: "Aphex Twin", anv: "", join: "" }],
          labels: [{ name: "Apollo", catno: "AMB 3922" }],
          formats: [{ name: "Vinyl", qty: "2", descriptions: ["LP"] }],
          genres: ["Electronic"],
          styles: ["Ambient", "Techno"],
        },
        notes: [
          { field_id: 1, value: "Mint (M)" },
          { field_id: 3, value: "120 x2" },
        ],
      },
    ],
  });

  const page2 = (baseUrl) => ({
    pagination: { page: 2, pages: 2, per_page: 2, items: 3 },
    releases: [
      {
        id: 103,
        instance_id: 9003,
        folder_id: 7,
        date_added: "2026-01-12T10:00:00Z",
        basic_information: {
          id: 103,
          title: "Geogaddi",
          year: 2002,
          thumb: `${baseUrl}/images/103-thumb.jpg`,
          cover_image: `${baseUrl}/images/103-cover.jpg`,
          artists: [{ name: "Boards Of Canada", anv: "", join: "" }],
          labels: [{ name: "Warp Records", catno: "WARPLP101" }],
          formats: [{ name: "Vinyl", qty: "3", descriptions: ["LP"] }],
          genres: ["Electronic"],
          styles: ["IDM"],
        },
        notes: [
          { field_id: 1, value: "Very Good Plus (VG+)" },
          { field_id: 3, value: "needs pricing" },
        ],
      },
    ],
  });

  const releaseDetail = (baseUrl, rid) => ({
    id: rid,
    title: rid === 101 ? "Homogenic" : rid === 102 ? "Selected Ambient Works 85-92" : "Geogaddi",
    year: rid === 101 ? 1997 : rid === 102 ? 1992 : 2002,
    country: "UK",
    released: "1997-09-22",
    artists: [
      {
        name: rid === 101 ? "Björk (2)" : rid === 102 ? "Aphex Twin" : "Boards Of Canada",
        anv: "",
        join: "",
      },
    ],
    labels: [
      {
        name: rid === 101 ? "One Little Indian (3)" : rid === 102 ? "Apollo" : "Warp Records",
        catno: rid === 101 ? "TPLP71" : rid === 102 ? "AMB 3922" : "WARPLP101",
      },
    ],
    formats: [{ name: "Vinyl", qty: "1", text: "180g", descriptions: ["LP"] }],
    genres: ["Electronic"],
    styles: rid === 101 ? ["IDM", "Leftfield"] : rid === 102 ? ["Ambient", "Techno"] : ["IDM"],
    tracklist: [
      { position: "", type_: "heading", title: "Side A", duration: "" },
      { position: "A1", type_: "track", title: "Hunter", duration: "4:15" },
    ],
    images: [
      { type: "secondary", uri: `${baseUrl}/images/${rid}-secondary.jpg` },
      { type: "primary", uri: `${baseUrl}/images/${rid}-primary.jpg`, uri150: `${baseUrl}/images/${rid}-150.jpg` },
    ],
    videos: [
      { uri: `https://www.youtube.com/watch?v=vid${rid}`, title: `Official - Hunter (${rid})`, duration: 255, embed: true },
    ],
  });

  let baseUrl = "";
  const server = http.createServer((req, res) => {
    const url = new URL(req.url, "http://127.0.0.1");
    state.requests.push({ method: req.method, path: url.pathname + url.search, auth: req.headers.authorization });

    if (req.headers.authorization !== "Discogs token=test-discogs-token") {
      res.writeHead(401, { "content-type": "application/json" });
      res.end(JSON.stringify({ message: "Invalid token" }));
      return;
    }

    const headers = {
      "content-type": "application/json",
      "x-discogs-ratelimit": "60",
      "x-discogs-ratelimit-remaining": String(state.rateLimitRemaining),
      "x-discogs-ratelimit-used": String(60 - state.rateLimitRemaining),
    };

    if (url.pathname === "/users/MoreviTBS/collection/folders") {
      res.writeHead(200, headers);
      res.end(
        JSON.stringify({
          folders: [
            { id: 0, name: "All", count: 3 },
            { id: 7, name: "Shop Stock", count: 3 },
          ],
        })
      );
      return;
    }

    if (url.pathname === "/users/MoreviTBS/collection/folders/7/releases") {
      const page = Number(url.searchParams.get("page") || "1");
      res.writeHead(200, headers);
      res.end(JSON.stringify(page === 1 ? page1(baseUrl) : page2(baseUrl)));
      return;
    }

    const relMatch = url.pathname.match(/^\/releases\/(\d+)$/);
    if (relMatch) {
      if (state.rateLimitNextOnce) {
        state.rateLimitNextOnce = false;
        res.writeHead(429, {
          "content-type": "application/json",
          "x-discogs-ratelimit": "60",
          "x-discogs-ratelimit-remaining": "0",
          "retry-after": "30",
        });
        res.end(JSON.stringify({ message: "Too many requests" }));
        return;
      }
      res.writeHead(200, headers);
      res.end(JSON.stringify(releaseDetail(baseUrl, Number(relMatch[1]))));
      return;
    }

    res.writeHead(404, headers);
    res.end(JSON.stringify({ message: "Not found" }));
  });

  return new Promise((resolve) => {
    server.listen(0, "127.0.0.1", () => {
      const addr = server.address();
      baseUrl = `http://127.0.0.1:${addr.port}`;
      resolve({
        baseUrl,
        state,
        close: () => new Promise((r) => server.close(r)),
      });
    });
  });
}

function startMockVercelServer() {
  const invalidations = [];
  const server = http.createServer((req, res) => {
    const chunks = [];
    req.on("data", (c) => chunks.push(c));
    req.on("end", () => {
      invalidations.push(JSON.parse(Buffer.concat(chunks).toString("utf8")));
      res.writeHead(200, { "content-type": "application/json" });
      res.end(JSON.stringify({ invalidated: true }));
    });
  });
  return new Promise((resolve) => {
    server.listen(0, "127.0.0.1", () => {
      const addr = server.address();
      resolve({
        baseUrl: `http://127.0.0.1:${addr.port}`,
        invalidations,
        close: () => new Promise((r) => server.close(r)),
      });
    });
  });
}

describe("Phase 4 Discogs import & draft review E2E (Nitro + real sqld + mock Discogs)", () => {
  beforeAll(async () => {
    const indexPath = path.join(serverFuncDir, "index.mjs");
    if (!fs.existsSync(indexPath)) {
      throw new Error(`Missing built Nitro output at ${indexPath}. Run pnpm --filter @morevi/web build first.`);
    }
    const mod = await import(indexPath);
    serverHandler = mod.default;
    mockDiscogs = await startMockDiscogsServer();
    mockVercel = await startMockVercelServer();
  });

  afterAll(async () => {
    await mockDiscogs?.close();
    await mockVercel?.close();
  });

  it("imports a Discogs folder across ticks via /api/cron, blocks unpriced drafts, edits & publishes drafts, and makes re-importing a no-op", async () => {
    const sqldPort = await getFreePort();
    const sqldDir = fs.mkdtempSync(path.join(os.tmpdir(), "morevi-p4-sqld-"));
    const sqldProc = spawn("sqld", ["--http-listen-addr", `127.0.0.1:${sqldPort}`, "--db-path", path.join(sqldDir, "data.sqld")], {
      stdio: "ignore",
    });
    const tursoUrl = `http://127.0.0.1:${sqldPort}`;

    const envKeys = [
      "TURSO_DATABASE_URL",
      "TURSO_AUTH_TOKEN",
      "CRON_SECRET",
      "ADMIN_SECRET",
      "DISCOGS_TOKEN",
      "DISCOGS_USERNAME",
      "DISCOGS_API_BASE_URL",
      "DISCOGS_MAX_REQUESTS",
      "DISCOGS_PER_PAGE",
      "VERCEL_API_TOKEN",
      "VERCEL_PROJECT_ID",
      "VERCEL_API_BASE_URL",
    ];
    const savedEnv = Object.fromEntries(envKeys.map((k) => [k, process.env[k]]));

    const reqCtxSymbol = Symbol.for("@vercel/request-context");
    const prevCtx = globalThis[reqCtxSymbol];
    const waitUntilPromises = [];
    globalThis[reqCtxSymbol] = {
      get: () => ({ waitUntil: (p) => waitUntilPromises.push(p) }),
    };

    try {
      await waitForPort(sqldPort);
      execFileSync(path.join(repoRoot, "scripts/migrate"), [], {
        env: { ...process.env, TURSO_DATABASE_URL: tursoUrl },
        stdio: "pipe",
      });

      process.env.TURSO_DATABASE_URL = tursoUrl;
      process.env.TURSO_AUTH_TOKEN = "";
      process.env.CRON_SECRET = "p4-cron-secret";
      process.env.ADMIN_SECRET = "p4-admin-secret";
      process.env.DISCOGS_TOKEN = "test-discogs-token";
      process.env.DISCOGS_USERNAME = "MoreviTBS";
      process.env.DISCOGS_API_BASE_URL = mockDiscogs.baseUrl;
      // 3 requests per chunk: 1 page list + 2 release details -> requires /api/cron to finish page 2!
      process.env.DISCOGS_MAX_REQUESTS = "3";
      process.env.DISCOGS_PER_PAGE = "2";
      process.env.VERCEL_API_TOKEN = "mock-vercel-tok";
      process.env.VERCEL_PROJECT_ID = "prj_mock";
      process.env.VERCEL_API_BASE_URL = mockVercel.baseUrl;

      const adminHeaders = { authorization: "Bearer p4-admin-secret" };

      // 1. Unauthenticated requests are rejected with 401
      const unauth = await serverHandler.fetch(new Request("http://localhost:3000/api/admin/discogs/folders"));
      expect(unauth.status).toBe(401);

      // 2. Admin lists Discogs collection folders
      const foldersRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/admin/discogs/folders", { headers: adminHeaders })
      );
      expect(foldersRes.status).toBe(200);
      const foldersBody = await foldersRes.json();
      expect(foldersBody.ok).toBe(true);
      expect(foldersBody.username).toBe("MoreviTBS");
      expect(foldersBody.folders).toEqual([
        { id: 0, name: "All", count: 3 },
        { id: 7, name: "Shop Stock", count: 3 },
      ]);

      // 3. Start import (runs chunk 1 inline: 1 page + 2 releases = 3 reqs -> pauses on budget!)
      const startRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/admin/discogs/import", {
          method: "POST",
          headers: { ...adminHeaders, "content-type": "application/json" },
          body: JSON.stringify({ folderId: 7 }),
        })
      );
      expect(startRes.status).toBe(200);
      const startBody = await startRes.json();
      expect(startBody.ok).toBe(true);
      expect(startBody.run.state).toBe("running");
      expect(startBody.run.createdCount).toBe(2);
      expect(startBody.step.status).toBe("paused");

      // Starting a second import while one is running returns 409 Conflict
      const dupStartRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/admin/discogs/import", {
          method: "POST",
          headers: { ...adminHeaders, "content-type": "application/json" },
          body: JSON.stringify({ folderId: 7 }),
        })
      );
      expect(dupStartRes.status).toBe(409);

      // 4. Simulate 429 rate-limit on the next cron tick -> pauses cleanly, then next tick finishes!
      mockDiscogs.state.rateLimitNextOnce = true;
      const cron429Res = await serverHandler.fetch(
        new Request("http://localhost:3000/api/cron", {
          method: "POST",
          headers: { authorization: "Bearer p4-cron-secret" },
        })
      );
      expect(cron429Res.status).toBe(200);
      const cron429Body = await cron429Res.json();
      expect(cron429Body.discogsImport.status).toBe("paused");
      expect(cron429Body.discogsImport.lastError).toContain("rate_limited:30");

      // Next cron tick finishes the 3rd record and marks the run completed!
      const cronDoneRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/cron", {
          method: "POST",
          headers: { authorization: "Bearer p4-cron-secret" },
        })
      );
      expect(cronDoneRes.status).toBe(200);
      const cronDoneBody = await cronDoneRes.json();
      expect(cronDoneBody.discogsImport.status).toBe("completed");
      expect(cronDoneBody.discogsImport.chunkCreated).toBe(1);
      expect(cronDoneBody.discogsImport.createdCount).toBe(3);

      // 5. Public storefront must NOT show any drafts before publishing!
      const pubPage = await serverHandler.fetch(new Request("http://localhost:3000/en"));
      expect(pubPage.status).toBe(200);
      const pubHtml = await pubPage.text();
      expect(pubHtml).not.toContain("Homogenic");
      expect(pubHtml).not.toContain("Geogaddi");

      // 6. Admin lists drafts and checks parsed metadata (prices, stock, cover images, YouTube links, categories)
      const draftsRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/admin/drafts", { headers: adminHeaders })
      );
      expect(draftsRes.status).toBe(200);
      const draftsBody = await draftsRes.json();
      expect(draftsBody.drafts).toHaveLength(3);

      const bjork = draftsBody.drafts.find((d) => d.discogsInstanceId === 9001);
      const aphex = draftsBody.drafts.find((d) => d.discogsInstanceId === 9002);
      const boc = draftsBody.drafts.find((d) => d.discogsInstanceId === 9003);

      expect(bjork.artist).toBe("Björk");
      expect(bjork.label).toBe("One Little Indian");
      expect(bjork.priceTetri).toBe(7999);
      expect(bjork.stock).toBe(1);
      expect(bjork.condition).toBe("Near Mint (NM or M-)");
      expect(bjork.coverImageUrl).toBe(`${mockDiscogs.baseUrl}/images/101-primary.jpg`);
      expect(bjork.imageUrls).toEqual([
        `${mockDiscogs.baseUrl}/images/101-primary.jpg`,
        `${mockDiscogs.baseUrl}/images/101-secondary.jpg`,
      ]);
      expect(bjork.tracks.find((t) => t.position === "A1").youtubeUrl).toBe("https://www.youtube.com/watch?v=vid101");
      expect(bjork.categories.map((c) => c.slug).sort()).toEqual(["electronic", "idm", "leftfield"]);

      expect(aphex.priceTetri).toBe(11999);
      expect(aphex.stock).toBe(2);

      // Unparseable price note ("needs pricing") -> draft with 0 tetri, blocked from publish!
      expect(boc.priceTetri).toBe(0);
      expect(boc.discogsNotes).toBe("needs pricing");
      const pubBlockedRes = await serverHandler.fetch(
        new Request(`http://localhost:3000/api/admin/drafts/${boc.id}/publish`, {
          method: "POST",
          headers: adminHeaders,
        })
      );
      expect(pubBlockedRes.status).toBe(400);
      expect((await pubBlockedRes.json()).error).toBe("price_required");

      // Edit unpriced draft to set price & descriptions, then publish -> cache tags invalidated!
      const patchRes = await serverHandler.fetch(
        new Request(`http://localhost:3000/api/admin/drafts/${boc.id}`, {
          method: "PATCH",
          headers: { ...adminHeaders, "content-type": "application/json" },
          body: JSON.stringify({
            priceTetri: 14999,
            descriptionEn: "Classic 3LP reissue",
            categories: ["Electronic", "Ambient"],
          }),
        })
      );
      expect(patchRes.status).toBe(200);
      const patched = (await patchRes.json()).draft;
      expect(patched.priceTetri).toBe(14999);
      expect(patched.descriptionEn).toBe("Classic 3LP reissue");

      const pubOkRes = await serverHandler.fetch(
        new Request(`http://localhost:3000/api/admin/drafts/${boc.id}/publish`, {
          method: "POST",
          headers: adminHeaders,
        })
      );
      expect(pubOkRes.status).toBe(200);
      expect(mockVercel.invalidations.length).toBeGreaterThanOrEqual(1);
      expect(mockVercel.invalidations.at(-1).tags).toEqual(expect.arrayContaining(["catalogue", `product:${boc.id}`]));

      // Published record now appears on storefront while drafts stay hidden!
      const pubPageAfter = await serverHandler.fetch(new Request("http://localhost:3000/en"));
      const pubHtmlAfter = await pubPageAfter.text();
      expect(pubHtmlAfter).toContain("Geogaddi");
      expect(pubHtmlAfter).not.toContain("Homogenic");

      // 7. Re-importing the exact same folder creates 0 drafts and changes nothing!
      const conn = tursoConnect({ url: tursoUrl });
      const beforeSnap = await conn.batch(
        [
          { sql: "SELECT id, slug, title, price_tetri, stock, status FROM products ORDER BY id", args: [] },
          { sql: "SELECT slug, name FROM categories ORDER BY slug", args: [] },
        ],
        "read"
      );

      // Increase budget so re-import finishes in one runNow + one cron tick
      process.env.DISCOGS_MAX_REQUESTS = "20";
      const reimportRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/admin/discogs/import", {
          method: "POST",
          headers: { ...adminHeaders, "content-type": "application/json" },
          body: JSON.stringify({ folderId: 7 }),
        })
      );
      expect(reimportRes.status).toBe(200);
      const reimportBody = await reimportRes.json();
      expect(reimportBody.run.state).toBe("completed");
      expect(reimportBody.run.createdCount).toBe(0);
      expect(reimportBody.run.skippedCount).toBe(3);

      const afterSnap = await conn.batch(
        [
          { sql: "SELECT id, slug, title, price_tetri, stock, status FROM products ORDER BY id", args: [] },
          { sql: "SELECT slug, name FROM categories ORDER BY slug", args: [] },
        ],
        "read"
      );
      expect(afterSnap[0].rows).toEqual(beforeSnap[0].rows);
      expect(afterSnap[1].rows).toEqual(beforeSnap[1].rows);

      // 8. Admin inspects a single draft via GET /api/admin/drafts/$id
      const singleDraftRes = await serverHandler.fetch(
        new Request(`http://localhost:3000/api/admin/drafts/${bjork.id}`, { headers: adminHeaders })
      );
      expect(singleDraftRes.status).toBe(200);
      expect((await singleDraftRes.json()).draft.id).toBe(bjork.id);

      // 9. Admin starts a run with runNow=false and cancels it via POST /api/admin/discogs/runs/$id/cancel
      const queuedRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/admin/discogs/import", {
          method: "POST",
          headers: { ...adminHeaders, "content-type": "application/json" },
          body: JSON.stringify({ folderId: 7, runNow: false }),
        })
      );
      expect(queuedRes.status).toBe(200);
      const queuedBody = await queuedRes.json();
      expect(queuedBody.run.state).toBe("running");

      const cancelRes = await serverHandler.fetch(
        new Request(`http://localhost:3000/api/admin/discogs/runs/${queuedBody.run.id}/cancel`, {
          method: "POST",
          headers: { ...adminHeaders, "content-type": "application/json" },
          body: JSON.stringify({ reason: "Stopped in E2E test" }),
        })
      );
      expect(cancelRes.status).toBe(200);
      const cancelBody = await cancelRes.json();
      expect(cancelBody.run.state).toBe("failed");
      expect(cancelBody.run.lastError).toBe("Stopped in E2E test");

      // 10. Admin runs history shows all 3 runs & no active run
      const runsRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/admin/discogs/runs", { headers: adminHeaders })
      );
      expect(runsRes.status).toBe(200);
      const runsBody = await runsRes.json();
      expect(runsBody.activeRun).toBeNull();
      expect(runsBody.runs).toHaveLength(3);

      // Verify zero image binaries were ever requested from Discogs server
      const imageRequests = mockDiscogs.state.requests.filter((r) => r.path.includes("/images/"));
      expect(imageRequests).toHaveLength(0);

      await Promise.allSettled(waitUntilPromises);
      await conn.close();
    } finally {
      globalThis[reqCtxSymbol] = prevCtx;
      for (const k of envKeys) {
        if (savedEnv[k] === undefined) delete process.env[k];
        else process.env[k] = savedEnv[k];
      }
      sqldProc.kill("SIGTERM");
      await new Promise((r) => sqldProc.once("exit", r));
      fs.rmSync(sqldDir, { recursive: true, force: true });
    }
  });
});

import { afterAll, beforeAll, describe, expect, it } from "vitest";
import { execFileSync, spawn } from "node:child_process";
import fs from "node:fs";
import http from "node:http";
import net from "node:net";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { connect as tursoConnect } from "@tursodatabase/serverless";
import sharp from "sharp";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const appRoot = path.resolve(__dirname, "..");
const repoRoot = path.resolve(appRoot, "../..");
const serverFuncDir = path.join(appRoot, ".vercel/output/functions/__server.func");

let serverHandler;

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

describe("Phase 5 WordPress / WooCommerce import, photo transfer, legacy orders & 301 redirects", () => {
  beforeAll(async () => {
    const indexPath = path.join(serverFuncDir, "index.mjs");
    if (!fs.existsSync(indexPath)) {
      throw new Error(`Missing built Nitro output at ${indexPath}. Run pnpm --filter @morevi/web build first.`);
    }
    const mod = await import(indexPath);
    serverHandler = mod.default;
  });

  it("imports WP products + sharp->Blob photos, customers, legacy_orders across /api/cron, serves 301 redirects, and makes re-import a no-op", async () => {
    const sqldPort = await getFreePort();
    const sqldDir = fs.mkdtempSync(path.join(os.tmpdir(), "morevi-p5-sqld-"));
    const sqldProc = spawn(
      "sqld",
      ["--http-listen-addr", `127.0.0.1:${sqldPort}`, "--db-path", path.join(sqldDir, "data.sqld")],
      { stdio: "ignore" }
    );
    const tursoUrl = `http://127.0.0.1:${sqldPort}`;

    // Real 64x64 PNG served by the mock WordPress uploads endpoint for sharp -> Blob upload testing
    const samplePng = await sharp({
      create: { width: 64, height: 64, channels: 4, background: { r: 154, g: 52, b: 18, alpha: 1 } },
    })
      .png()
      .toBuffer();

    const blobUploads = [];
    const blobServer = http.createServer((req, res) => {
      const chunks = [];
      req.on("data", (c) => chunks.push(c));
      req.on("end", () => {
        const buf = Buffer.concat(chunks);
        blobUploads.push({
          method: req.method,
          url: req.url,
          auth: req.headers["authorization"],
          contentType: req.headers["x-content-type"],
          randomSuffix: req.headers["x-add-random-suffix"],
          bytes: buf.length,
        });
        res.statusCode = 200;
        res.setHeader("content-type", "application/json");
        res.end(JSON.stringify({ url: `https://blob.morevi.test${req.url}` }));
      });
    });

    await new Promise((resolve) => blobServer.listen(0, "127.0.0.1", resolve));
    const blobBaseUrl = `http://127.0.0.1:${blobServer.address().port}`;

    let wpBaseUrl = "";
    const wpServer = http.createServer((req, res) => {
      const u = new URL(req.url, "http://127.0.0.1");
      if (u.pathname === "/wp-content/uploads/homogenic.png") {
        res.statusCode = 200;
        res.setHeader("content-type", "image/png");
        res.end(samplePng);
        return;
      }
      if (req.headers["authorization"] !== `Basic ${Buffer.from("ck_live:cs_live").toString("base64")}`) {
        res.statusCode = 401;
        res.setHeader("content-type", "application/json");
        res.end(JSON.stringify({ message: "unauthorized" }));
        return;
      }
      res.statusCode = 200;
      res.setHeader("content-type", "application/json");
      const page = Number(u.searchParams.get("page") || "1");
      if (u.pathname === "/wp-json/wc/v3/products") {
        res.setHeader("X-WP-TotalPages", "1");
        res.end(
          JSON.stringify(
            page === 1
              ? [
                  {
                    id: 501,
                    name: "Björk - Homogenic",
                    slug: "bjork-homogenic",
                    permalink: "https://morevi.ge/product/bjork-homogenic/",
                    status: "publish",
                    short_description:
                      'ლეიბლი - One Little Indian / TPLP71\nწელი - 1997\n<table class="playlist"><tbody><tr class="tracklist_track track"><td class="tracklist_track_pos">A1</td><td class="track"><a href="https://www.youtube.com/watch?v=dQw4w9WgXcQ">Hunter 4:15</a></td></tr></tbody></table>\nმდგომარეობა <strong><span style="color: #339966">ახალივით (NM)</span></strong>',
                    description: "",
                    price: "79.99",
                    regular_price: "79.99",
                    manage_stock: true,
                    stock_quantity: 2,
                    stock_status: "instock",
                    images: [{ src: `${wpBaseUrl}/wp-content/uploads/homogenic.png`, alt: "Homogenic" }],
                    categories: [{ id: 10, name: "Electronic", slug: "electronic" }],
                  },
                ]
              : []
          )
        );
        return;
      }
      if (u.pathname === "/wp-json/wc/v3/customers") {
        res.setHeader("X-WP-TotalPages", "1");
        res.end(
          JSON.stringify(
            page === 1
              ? [
                  {
                    id: 601,
                    email: "Nino@Morevi.GE",
                    first_name: "Nino",
                    last_name: "K.",
                    billing: { phone: "+995555112233" },
                  },
                ]
              : []
          )
        );
        return;
      }
      if (u.pathname === "/wp-json/wc/v3/orders") {
        res.setHeader("X-WP-TotalPages", "1");
        res.end(
          JSON.stringify(
            page === 1
              ? [
                  {
                    id: 701,
                    number: "WP-1042",
                    status: "completed",
                    currency: "GEL",
                    total: "79.99",
                    billing: { email: "nino@morevi.ge", first_name: "Nino", last_name: "K.", phone: "+995555112233" },
                    line_items: [{ name: "Björk - Homogenic", quantity: 1, total: "79.99", product_id: 501, sku: "TPLP71" }],
                  },
                ]
              : []
          )
        );
        return;
      }
      res.statusCode = 404;
      res.end(JSON.stringify({ message: "not found" }));
    });
    await new Promise((resolve) => wpServer.listen(0, "127.0.0.1", resolve));
    wpBaseUrl = `http://127.0.0.1:${wpServer.address().port}`;

    const envKeys = [
      "TURSO_DATABASE_URL",
      "TURSO_AUTH_TOKEN",
      "ADMIN_SECRET",
      "CRON_SECRET",
      "WP_HOST",
      "WP_KEY",
      "WP_SECRET",
      "WP_MAX_PAGES",
      "WP_PER_PAGE",
      "BLOB_READ_WRITE_TOKEN",
      "BLOB_API_BASE_URL",
    ];
    const savedEnv = Object.fromEntries(envKeys.map((k) => [k, process.env[k]]));

    try {
      await waitForPort(sqldPort);
      execFileSync(path.join(repoRoot, "scripts/migrate"), [], {
        env: { ...process.env, TURSO_DATABASE_URL: tursoUrl },
        stdio: "pipe",
      });

      process.env.TURSO_DATABASE_URL = tursoUrl;
      process.env.TURSO_AUTH_TOKEN = "";
      process.env.ADMIN_SECRET = "p5-admin-secret";
      process.env.CRON_SECRET = "p5-cron-secret";
      process.env.WP_HOST = wpBaseUrl;
      process.env.WP_KEY = "ck_live";
      process.env.WP_SECRET = "cs_live";
      process.env.WP_MAX_PAGES = "1";
      process.env.WP_PER_PAGE = "10";
      process.env.BLOB_READ_WRITE_TOKEN = "blob-secret-token";
      process.env.BLOB_API_BASE_URL = blobBaseUrl;

      const adminHeaders = { authorization: "Bearer p5-admin-secret", "content-type": "application/json" };
      const cronHeaders = { authorization: "Bearer p5-cron-secret" };

      // 1. Unauthorized call rejected
      const unauth = await serverHandler.fetch(new Request("http://localhost:3000/api/admin/wordpress/runs"));
      expect(unauth.status).toBe(401);

      // 2. Start import (runs tick 1: products page + sharp->Blob upload)
      const startRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/admin/wordpress/import", {
          method: "POST",
          headers: adminHeaders,
          body: JSON.stringify({ perPage: 10, runNow: true }),
        })
      );
      expect(startRes.status).toBe(200);
      const startBody = await startRes.json();
      expect(startBody.ok).toBe(true);
      expect(startBody.run.state).toBe("running");
      expect(startBody.step.chunkCreated).toBe(1);

      // Verify sharp converted the PNG to WebP and uploaded deterministically to Blob
      expect(blobUploads).toHaveLength(1);
      expect(blobUploads[0].url).toBe("/wp-photos/501/0.webp");
      expect(blobUploads[0].contentType).toBe("image/webp");
      expect(blobUploads[0].randomSuffix).toBe("0");
      expect(blobUploads[0].bytes).toBeGreaterThan(0);

      // 3. Cron tick 2 (customers) & tick 3 (orders -> completed)
      const cron2 = await (await serverHandler.fetch(new Request("http://localhost:3000/api/cron", { headers: cronHeaders }))).json();
      expect(cron2.wordpressImport.status).toBe("paused");
      expect(cron2.wordpressImport.chunkCreated).toBe(1);

      const cron3 = await (await serverHandler.fetch(new Request("http://localhost:3000/api/cron", { headers: cronHeaders }))).json();
      expect(cron3.wordpressImport.status).toBe("completed");
      expect(cron3.wordpressImport.state).toBe("completed");
      expect(cron3.wordpressImport.chunkCreated).toBe(1);

      // 4. Imported product renders live in Georgian & English with Blob WebP photo, parsed metadata, and YouTube tracklist
      const detailRes = await serverHandler.fetch(new Request("http://localhost:3000/records/bjork-homogenic"));
      expect(detailRes.status).toBe(200);
      const detailHtml = await detailRes.text();
      expect(detailHtml).toContain("Björk — Homogenic");
      expect(detailHtml).toContain("One Little Indian");
      expect(detailHtml).toContain("TPLP71");
      expect(detailHtml).toContain("1997");
      expect(detailHtml).toContain("Hunter");
      expect(detailHtml).toContain("https://blob.morevi.test/wp-photos/501/0.webp");

      // 5. Old WordPress URLs return 301 Moved Permanently with CDN cache headers
      const oldProdKa = await serverHandler.fetch(new Request("http://localhost:3000/product/bjork-homogenic/?utm_source=ig"));
      expect(oldProdKa.status).toBe(301);
      expect(oldProdKa.headers.get("location")).toBe("/records/bjork-homogenic");
      expect(oldProdKa.headers.get("vercel-cache-tag")).toBe("redirects,catalogue");

      const oldProdEn = await serverHandler.fetch(new Request("http://localhost:3000/en/product/bjork-homogenic/"));
      expect(oldProdEn.status).toBe(301);
      expect(oldProdEn.headers.get("location")).toBe("/en/records/bjork-homogenic");

      const oldCat = await serverHandler.fetch(new Request("http://localhost:3000/product-category/electronic/"));
      expect(oldCat.status).toBe(301);
      expect(oldCat.headers.get("location")).toBe("/?category=electronic");

      const oldShop = await serverHandler.fetch(new Request("http://localhost:3000/shop/"));
      expect(oldShop.status).toBe(301);
      expect(oldShop.headers.get("location")).toBe("/");

      const oldAccount = await serverHandler.fetch(new Request("http://localhost:3000/en/my-account"));
      expect(oldAccount.status).toBe(301);
      expect(oldAccount.headers.get("location")).toBe("/en/profile");

      // Unknown path still returns genuine 404
      const missingRes = await serverHandler.fetch(new Request("http://localhost:3000/product/does-not-exist"));
      expect(missingRes.status).toBe(404);

      // 6. Verify legacy_orders isolated from stock/live orders
      const conn = tursoConnect({ url: tursoUrl });
      const [stockRes, liveRes, legacyRes] = await conn.batch(
        [
          { sql: "SELECT stock FROM products WHERE slug = 'bjork-homogenic'", args: [] },
          { sql: "SELECT COUNT(*) AS n FROM orders", args: [] },
          { sql: "SELECT order_number, customer_email, total_tetri FROM legacy_orders", args: [] },
        ],
        "read"
      );
      expect(Number(stockRes.rows[0].stock)).toBe(2);
      expect(Number(liveRes.rows[0].n)).toBe(0);
      expect(legacyRes.rows).toHaveLength(1);
      expect(legacyRes.rows[0].order_number).toBe("WP-1042");
      expect(legacyRes.rows[0].customer_email).toBe("nino@morevi.ge");
      expect(Number(legacyRes.rows[0].total_tetri)).toBe(7999);
      await conn.close();

      // 7. Re-running the full import creates 0 new records across all stages
      const reRun1 = await (
        await serverHandler.fetch(
          new Request("http://localhost:3000/api/admin/wordpress/import", {
            method: "POST",
            headers: adminHeaders,
            body: JSON.stringify({ perPage: 10, runNow: true }),
          })
        )
      ).json();
      expect(reRun1.step.chunkCreated).toBe(0);
      const reRun2 = await (await serverHandler.fetch(new Request("http://localhost:3000/api/cron", { headers: cronHeaders }))).json();
      expect(reRun2.wordpressImport.chunkCreated).toBe(0);
      const reRun3 = await (await serverHandler.fetch(new Request("http://localhost:3000/api/cron", { headers: cronHeaders }))).json();
      expect(reRun3.wordpressImport.status).toBe("completed");
      expect(reRun3.wordpressImport.chunkCreated).toBe(0);
      // Re-importing already-present WP products must skip photo download & Blob upload completely
      expect(blobUploads).toHaveLength(1);
    } finally {
      for (const k of envKeys) {
        if (savedEnv[k] === undefined) delete process.env[k];
        else process.env[k] = savedEnv[k];
      }
      await new Promise((resolve) => wpServer.close(resolve));
      await new Promise((resolve) => blobServer.close(resolve));
      sqldProc.kill("SIGTERM");
      await new Promise((r) => sqldProc.once("exit", r));
      fs.rmSync(sqldDir, { recursive: true, force: true });
    }
  });
});

import { afterAll, beforeAll, describe, expect, it } from "vitest";
import { execFileSync, spawn } from "node:child_process";
import fs from "node:fs";
import net from "node:net";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";
import zlib from "node:zlib";
import { connect as tursoConnect } from "@tursodatabase/serverless";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const appRoot = path.resolve(__dirname, "..");
const repoRoot = path.resolve(appRoot, "../..");
const vercelOutputDir = path.join(appRoot, ".vercel/output");
const serverFuncDir = path.join(vercelOutputDir, "functions/__server.func");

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

describe("Phase 6 bilingual storefront & admin UI + bundle budget", () => {
  beforeAll(async () => {
    const indexPath = path.join(serverFuncDir, "index.mjs");
    if (!fs.existsSync(indexPath)) {
      throw new Error(`Missing built Nitro output at ${indexPath}. Run pnpm --filter @morevi/web build first.`);
    }
    const mod = await import(indexPath);
    serverHandler = mod.default;
  });

  it("keeps browser JS gzipped bundle within 200 KB and leaks zero server/driver code", () => {
    const assetsDir = path.join(vercelOutputDir, "static/assets");
    const jsFiles = fs.readdirSync(assetsDir).filter((f) => f.endsWith(".js"));
    expect(jsFiles.length).toBeGreaterThan(0);

    let totalGzipBytes = 0;
    const forbidden = [
      "@tursodatabase/serverless",
      "Turso.Server",
      "Turso.Import",
      "Turso.Shop",
      "Server.Database",
      "Server.Cache",
      "Server.Crypto",
      "Server.Vercel",
      "Server.Image",
      "Server.ShopApi",
      "Server.ImportApi",
      "Server.ShopRuntime",
      "Server.ImportRuntime",
      "Server.WpImportApi",
      "Server.WpImportRuntime",
      "Server.Redirects",
      "Bank.Server",
      "Mail.Server",
      "Discogs.Server",
      "WordPress.Server",
      "CRON_SECRET",
      "ADMIN_SECRET",
      "DISCOGS_TOKEN",
      "WP_SECRET",
      "BLOB_READ_WRITE_TOKEN",
      "TURSO_AUTH_TOKEN",
      "node:crypto",
    ];

    for (const file of jsFiles) {
      const buf = fs.readFileSync(path.join(assetsDir, file));
      totalGzipBytes += zlib.gzipSync(buf).byteLength;
      const code = buf.toString("utf8");
      for (const token of forbidden) {
        expect(code, `Found forbidden server token "${token}" in ${file}`).not.toContain(token);
      }
    }

    // Budget from PLAN.md: keep total gzipped browser JS well under 200 KB,
    // verify framework vendor chunk + auto-split routes + lazy Admin.Dashboard, and zero SSR cache headers in client JS.
    expect(totalGzipBytes).toBeLessThan(200 * 1024);

    const frameworkChunk = jsFiles.find((f) => f.startsWith("framework-"));
    expect(frameworkChunk, "Expected cached framework vendor chunk").toBeTruthy();

    for (const prefix of ["routes-", "cart-", "profile-", "_slug-", "_token-"]) {
      const routeChunk = jsFiles.find((f) => f.startsWith(prefix));
      expect(routeChunk, `Expected split route chunk ${prefix}*.js`).toBeTruthy();
      expect(fs.statSync(path.join(assetsDir, routeChunk)).size, `Expected ${routeChunk} to hold split route UI, not a stub`).toBeGreaterThan(500);
    }

    const adminLazyChunk = jsFiles.find((f) => f.startsWith("Admin.Dashboard-"));
    expect(adminLazyChunk, "Expected Admin.Dashboard to be split into its own lazy chunk").toBeTruthy();

    const entryChunk = jsFiles.find((f) => f.startsWith("index-"));
    expect(entryChunk, "Expected main index entry chunk").toBeTruthy();
    const entryBuf = fs.readFileSync(path.join(assetsDir, entryChunk));
    const entryGzipBytes = zlib.gzipSync(entryBuf).byteLength;
    expect(entryGzipBytes).toBeLessThan(20 * 1024);
    const entryCode = entryBuf.toString("utf8");
    expect(entryCode, "Admin API client should stay in the lazy Admin.Dashboard chunk").not.toContain("/api/admin/drafts?limit=100");
    expect(entryCode, "Admin API client should stay in the lazy Admin.Dashboard chunk").not.toContain("/api/admin/products?limit=200");
    const adminLazyCode = fs.readFileSync(path.join(assetsDir, adminLazyChunk), "utf8");
    expect(adminLazyCode).toContain("/api/admin/drafts?limit=100");

    for (const file of jsFiles) {
      const code = fs.readFileSync(path.join(assetsDir, file), "utf8");
      expect(code, `SSR cache header leaked into ${file}`).not.toContain("vercel-cache-tag");
      expect(code, `SSR Cache-Control leaked into ${file}`).not.toContain("s-maxage");
    }

    // Regression guard: ensure purs-backend-es did not dead-code-eliminate form preventDefault calls.
    for (const modName of ["Routes.Cart", "Routes.Profile", "Admin.Dashboard"]) {
      const compiled = fs.readFileSync(path.join(repoRoot, "output-es", modName, "index.js"), "utf8");
      expect(compiled, `Expected ${modName} to retain preventDefault after purs-backend-es`).toContain("preventDefault(");
    }
  });

  it("renders all bilingual storefront & admin routes and serves /api/auth/me, /api/admin/orders, and /api/admin/products", async () => {
    const sqldPort = await getFreePort();
    const sqldDir = fs.mkdtempSync(path.join(os.tmpdir(), "morevi-p6-sqld-"));
    const sqldProc = spawn("sqld", ["--http-listen-addr", `127.0.0.1:${sqldPort}`, "--db-path", path.join(sqldDir, "data.sqld")], {
      stdio: "ignore",
    });
    const tursoUrl = `http://127.0.0.1:${sqldPort}`;

    const envKeys = ["TURSO_DATABASE_URL", "TURSO_AUTH_TOKEN", "ADMIN_SECRET"];
    const savedEnv = Object.fromEntries(envKeys.map((k) => [k, process.env[k]]));

    try {
      await waitForPort(sqldPort);
      execFileSync(path.join(repoRoot, "scripts/migrate"), [], {
        env: { ...process.env, TURSO_DATABASE_URL: tursoUrl },
        stdio: "pipe",
      });

      const conn = tursoConnect({ url: tursoUrl });
      const nowMs = Date.now();
      await conn.batch(
        [
          {
            sql: `INSERT INTO products (
                    id, slug, artist, title, label, catno, year, country, format, condition,
                    price_tetri, stock, description_ka, description_en,
                    cover_image_url, images_json, tracks_json, status, created_at, updated_at
                  ) VALUES (
                    'rec-ui-1', 'bjork-homogenic', 'Björk', 'Homogenic', 'One Little Indian', 'TPLP71',
                    1997, 'UK', 'Vinyl, LP, 180g', 'Near Mint (NM or M-)',
                    7999, 2, 'ქართული აღწერა', 'English description',
                    'https://img.example/homogenic.jpg',
                    '["https://img.example/homogenic.jpg","https://img.example/homogenic-back.jpg"]',
                    '[{"position":"A1","title":"Hunter","duration":"4:15","trackType":"track","youtubeUrl":"https://www.youtube.com/watch?v=dQw4w9WgXcQ"}]',
                    'active', ?1, ?1
                  )`,
            args: [nowMs],
          },
          {
            sql: "INSERT INTO categories (id, slug, name) VALUES ('cat-elec', 'electronic', 'Electronic')",
            args: [],
          },
          {
            sql: "INSERT INTO product_categories (product_id, category_id) VALUES ('rec-ui-1', 'cat-elec')",
            args: [],
          },
          {
            sql: `INSERT INTO legacy_orders (id, order_number, customer_email, status, total_tetri, currency, items_json, created_at)
                  VALUES ('leg-1', 'WP-1042', 'buyer@morevi.ge', 'completed', 9500, 'GEL', '[]', ?1)`,
            args: [nowMs],
          },
        ],
        "immediate"
      );

      process.env.TURSO_DATABASE_URL = tursoUrl;
      process.env.TURSO_AUTH_TOKEN = "";
      process.env.ADMIN_SECRET = "p6-admin-secret";

      // 1. Catalogue pages (/ and /en) render cover art, category chips, price, and no Set-Cookie
      const kaHome = await serverHandler.fetch(new Request("http://localhost:3000/"));
      expect(kaHome.status).toBe(200);
      expect(kaHome.headers.get("set-cookie")).toBeNull();
      expect(kaHome.headers.get("vercel-cache-tag")).toBe("catalogue");
      const kaHomeHtml = await kaHome.text();
      expect(kaHomeHtml).toContain("Björk — Homogenic");
      expect(kaHomeHtml).toContain("TPLP71");
      expect(kaHomeHtml).toContain("Electronic");
      expect(kaHomeHtml).toContain("79.99");
      expect(kaHomeHtml).toContain("ახალივით (NM)");
      expect(kaHomeHtml).toContain("https://img.example/homogenic.jpg");

      const enHome = await serverHandler.fetch(new Request("http://localhost:3000/en"));
      expect(enHome.status).toBe(200);
      const enHomeHtml = await enHome.text();
      expect(enHomeHtml).toContain("Near Mint (NM or M-)");
      expect(enHomeHtml).toContain("Add to cart");

      // Numeric query params (e.g. album title "1999") survive TanStack's JSON search parser via SearchCodec string coercion
      const numericQueryRaw = await serverHandler.fetch(new Request("http://localhost:3000/en?q=1999"));
      const numericQueryRes =
        numericQueryRaw.status === 307
          ? await serverHandler.fetch(new Request(new URL(numericQueryRaw.headers.get("location"), "http://localhost:3000")))
          : numericQueryRaw;
      expect(numericQueryRes.status).toBe(200);
      const numericQueryHtml = await numericQueryRes.text();
      expect(numericQueryHtml).toContain('value="1999"');

      // 2. Record detail page renders gallery, metadata, and tracklist preview button (and 404 has short-TTL catalogue tag)
      const enDetail = await serverHandler.fetch(new Request("http://localhost:3000/en/records/bjork-homogenic"));
      expect(enDetail.status).toBe(200);
      expect(enDetail.headers.get("vercel-cache-tag")).toBe("product:rec-ui-1,catalogue");
      expect(enDetail.headers.get("set-cookie")).toBeNull();
      const enDetailHtml = await enDetail.text();
      expect(enDetailHtml).toContain("English description");
      expect(enDetailHtml).toContain("Hunter");
      expect(enDetailHtml).toContain("Listen");
      expect(enDetailHtml).toContain("1997");

      const missingDetail = await serverHandler.fetch(new Request("http://localhost:3000/en/records/no-such-vinyl"));
      expect(missingDetail.status).toBe(404);
      expect(missingDetail.headers.get("vercel-cache-tag")).toBe("catalogue");
      expect(missingDetail.headers.get("set-cookie")).toBeNull();

      // 3. Cart, Order (including BOG ?reconcile=1), Profile, Admin pages SSR cleanly in both languages
      for (const routePath of ["/cart", "/en/cart", "/orders/demo-token?reconcile=1", "/en/orders/demo-token?reconcile=1", "/profile", "/en/profile", "/admin", "/en/admin"]) {
        const res = await serverHandler.fetch(new Request(`http://localhost:3000${routePath}`));
        expect(res.status, `Route ${routePath} should return 200`).toBe(200);
      }

      // 4. GET /api/auth/me returns unauthenticated cleanly when no cookie
      const meAnon = await serverHandler.fetch(new Request("http://localhost:3000/api/auth/me"));
      expect(meAnon.status).toBe(200);
      expect(meAnon.headers.get("cache-control")).toBe("no-store");
      const meAnonBody = await meAnon.json();
      expect(meAnonBody.authenticated).toBe(false);
      expect(meAnonBody.orders).toEqual([]);

      // 5. GET /api/admin/orders and /api/admin/products enforce admin auth and return live data
      const unauthAdmin = await serverHandler.fetch(new Request("http://localhost:3000/api/admin/products"));
      expect(unauthAdmin.status).toBe(401);

      const adminHeaders = { authorization: "Bearer p6-admin-secret" };
      const prodRes = await serverHandler.fetch(new Request("http://localhost:3000/api/admin/products", { headers: adminHeaders }));
      expect(prodRes.status).toBe(200);
      const prodBody = await prodRes.json();
      expect(prodBody.products).toHaveLength(1);
      expect(prodBody.products[0].id).toBe("rec-ui-1");
      expect(prodBody.products[0].stock).toBe(2);
      expect(prodBody.products[0].reservedOnline).toBe(0);

      const ordRes = await serverHandler.fetch(new Request("http://localhost:3000/api/admin/orders", { headers: adminHeaders }));
      expect(ordRes.status).toBe(200);
      expect((await ordRes.json()).orders).toEqual([]);

      await conn.close();
    } finally {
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

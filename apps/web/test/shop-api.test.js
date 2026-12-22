import { afterAll, beforeAll, describe, expect, it } from "vitest";
import { execFileSync, spawn } from "node:child_process";
import crypto from "node:crypto";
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
const outputEsDir = path.join(repoRoot, "output-es");
const vercelOutputDir = path.join(appRoot, ".vercel/output");
const serverFuncDir = path.join(vercelOutputDir, "functions/__server.func");

let harnessMod;
let serverHandler;
let rsaKeys;
let mockBog;
let mockResend;
let mockWebhook;
let mockVercel;

function getHeader(res, name) {
  const lower = name.toLowerCase();
  const found = res.headers.find((h) => h.name.toLowerCase() === lower);
  return found ? found.value : null;
}

function getHeaders(res, name) {
  const lower = name.toLowerCase();
  return res.headers.filter((h) => h.name.toLowerCase() === lower).map((h) => h.value);
}

function extractCookiePair(setCookieValue) {
  return setCookieValue.split(";")[0];
}

function parseBody(res) {
  return JSON.parse(res.bodyText);
}

function startMockBogServer() {
  const state = {
    tokenRequests: 0,
    createdOrders: [],
    idempotencyMap: new Map(),
    receipts: new Map(),
    refundRequests: [],
    nextOrderSeq: 1,
    nextCreateFailure: null,
    nextRefundFailure: null,
  };

  const server = http.createServer((req, res) => {
    const chunks = [];
    req.on("data", (c) => chunks.push(c));
    req.on("end", () => {
      const bodyText = Buffer.concat(chunks).toString("utf8");
      const url = new URL(req.url, "http://127.0.0.1");

      if (req.method === "POST" && url.pathname === "/oauth/token") {
        state.tokenRequests += 1;
        res.writeHead(200, { "content-type": "application/json" });
        res.end(JSON.stringify({ access_token: `bog-tok-${state.tokenRequests}`, expires_in: 3600 }));
        return;
      }

      if (req.headers.authorization !== `Bearer bog-tok-${state.tokenRequests}`) {
        res.writeHead(401, { "content-type": "application/json" });
        res.end(JSON.stringify({ message: "Unauthorized" }));
        return;
      }

      if (req.method === "POST" && url.pathname === "/payments/v1/ecommerce/orders") {
        if (state.nextCreateFailure) {
          const fail = state.nextCreateFailure;
          state.nextCreateFailure = null;
          res.writeHead(fail.status, { "content-type": "application/json" });
          res.end(JSON.stringify(fail.body));
          return;
        }
        const idemKey = req.headers["idempotency-key"];
        const parsed = JSON.parse(bodyText);
        if (idemKey && state.idempotencyMap.has(idemKey)) {
          const existing = state.idempotencyMap.get(idemKey);
          res.writeHead(200, { "content-type": "application/json" });
          res.end(JSON.stringify(existing.response));
          return;
        }
        const bogOrderId = `bog-order-${state.nextOrderSeq++}`;
        const redirectUrl = `https://pay.bog.mock/checkout/${bogOrderId}`;
        const response = {
          id: bogOrderId,
          _links: {
            redirect: { href: redirectUrl },
            details: { href: `https://api.bog.mock/payments/v1/receipt/${bogOrderId}` },
          },
        };
        const record = {
          bogOrderId,
          idempotencyKey: idemKey,
          acceptLanguage: req.headers["accept-language"],
          request: parsed,
          response,
        };
        state.createdOrders.push(record);
        if (idemKey) state.idempotencyMap.set(idemKey, record);
        state.receipts.set(bogOrderId, {
          order_id: bogOrderId,
          external_order_id: parsed.external_order_id,
          order_status: { key: "created" },
          purchase_units: {
            request_amount: String(parsed.purchase_units.total_amount),
            currency_code: "GEL",
          },
        });
        res.writeHead(200, { "content-type": "application/json" });
        res.end(JSON.stringify(response));
        return;
      }

      if (req.method === "GET" && url.pathname.startsWith("/payments/v1/receipt/")) {
        const bogOrderId = decodeURIComponent(url.pathname.slice("/payments/v1/receipt/".length));
        const receipt = state.receipts.get(bogOrderId);
        if (!receipt) {
          res.writeHead(404, { "content-type": "application/json" });
          res.end(JSON.stringify({ message: "Not found" }));
          return;
        }
        res.writeHead(200, { "content-type": "application/json" });
        res.end(JSON.stringify(receipt));
        return;
      }

      if (req.method === "POST" && url.pathname.startsWith("/payments/v1/payment/refund/")) {
        const bogOrderId = decodeURIComponent(url.pathname.slice("/payments/v1/payment/refund/".length));
        const idemKey = req.headers["idempotency-key"];
        state.refundRequests.push({ bogOrderId, idempotencyKey: idemKey });
        if (state.nextRefundFailure) {
          const fail = state.nextRefundFailure;
          state.nextRefundFailure = null;
          res.writeHead(fail.status, { "content-type": "application/json" });
          res.end(JSON.stringify(fail.body));
          return;
        }
        const existingReceipt = state.receipts.get(bogOrderId);
        if (existingReceipt) {
          existingReceipt.order_status = { key: "refund_requested" };
        }
        res.writeHead(200, { "content-type": "application/json" });
        res.end(JSON.stringify({ key: "request_received", message: "Refund queued", action_id: `act-${bogOrderId}` }));
        return;
      }

      res.writeHead(404, { "content-type": "application/json" });
      res.end(JSON.stringify({ message: `Unhandled BOG route ${req.method} ${url.pathname}` }));
    });
  });

  return new Promise((resolve, reject) => {
    server.listen(0, "127.0.0.1", () => {
      const { port } = server.address();
      const baseUrl = `http://127.0.0.1:${port}`;
      resolve({
        baseUrl,
        authUrl: `${baseUrl}/oauth/token`,
        state,
        setReceiptStatus(bogOrderId, key, opts = {}) {
          const existing = state.receipts.get(bogOrderId) || {
            order_id: bogOrderId,
            order_status: { key },
            purchase_units: { request_amount: "0.00", currency_code: "GEL" },
          };
          existing.order_status = { key };
          if (opts.transferAmount !== undefined) {
            existing.purchase_units.transfer_amount = opts.transferAmount;
          }
          if (opts.requestAmount !== undefined) {
            existing.purchase_units.request_amount = opts.requestAmount;
          }
          if (opts.currency !== undefined) {
            existing.purchase_units.currency_code = opts.currency;
          }
          state.receipts.set(bogOrderId, existing);
        },
        close: () => new Promise((r) => server.close(r)),
      });
    });
    server.on("error", reject);
  });
}

function startMockResendServer() {
  const state = {
    sent: [],
    failAllWithStatus: null,
    nextSeq: 1,
  };

  const server = http.createServer((req, res) => {
    const chunks = [];
    req.on("data", (c) => chunks.push(c));
    req.on("end", () => {
      const bodyText = Buffer.concat(chunks).toString("utf8");
      if (req.method === "POST" && req.url === "/emails") {
        const record = {
          authorization: req.headers.authorization,
          idempotencyKey: req.headers["idempotency-key"] ?? null,
          body: JSON.parse(bodyText),
        };
        state.sent.push(record);
        if (state.failAllWithStatus !== null) {
          res.writeHead(state.failAllWithStatus, { "content-type": "application/json" });
          res.end(JSON.stringify({ name: "internal_server_error", message: "Simulated mail outage" }));
          return;
        }
        res.writeHead(200, { "content-type": "application/json" });
        res.end(JSON.stringify({ id: `email-${state.nextSeq++}` }));
        return;
      }
      res.writeHead(404);
      res.end();
    });
  });

  return new Promise((resolve, reject) => {
    server.listen(0, "127.0.0.1", () => {
      const { port } = server.address();
      resolve({
        baseUrl: `http://127.0.0.1:${port}`,
        state,
        close: () => new Promise((r) => server.close(r)),
      });
    });
    server.on("error", reject);
  });
}

function startMockWebhookServer() {
  const received = [];
  const server = http.createServer((req, res) => {
    const chunks = [];
    req.on("data", (c) => chunks.push(c));
    req.on("end", () => {
      const bodyText = Buffer.concat(chunks).toString("utf8");
      received.push({
        method: req.method,
        url: req.url,
        contentType: req.headers["content-type"],
        body: bodyText ? JSON.parse(bodyText) : null,
      });
      res.writeHead(200, { "content-type": "application/json" });
      res.end(JSON.stringify({ ok: true }));
    });
  });

  return new Promise((resolve, reject) => {
    server.listen(0, "127.0.0.1", () => {
      const { port } = server.address();
      resolve({
        url: `http://127.0.0.1:${port}/alerts`,
        received,
        close: () => new Promise((r) => server.close(r)),
      });
    });
    server.on("error", reject);
  });
}

function signCallbackPayload(rawBytes, privateKeyPem = rsaKeys.privateKey) {
  const signer = crypto.createSign("RSA-SHA256");
  signer.update(rawBytes);
  signer.end();
  return signer.sign(privateKeyPem, "base64");
}

function makeHarness(overrides = {}) {
  const raw = harnessMod.createHarness({
    bogAuthUrl: mockBog.authUrl,
    bogApiBaseUrl: mockBog.baseUrl,
    bogClientId: "test-bog-client",
    bogClientSecret: "test-bog-secret",
    bogPublicKeyPem: rsaKeys.publicKey,
    bogCallbackUrl: "https://morevi.ge/api/bank/callback",
    bogSuccessUrl: "https://morevi.ge/checkout/return?status=success",
    bogFailUrl: "https://morevi.ge/checkout/return?status=fail",
    resendApiBaseUrl: mockResend.baseUrl,
    resendApiKey: "re_test_key_123",
    mailFrom: "Morevi <orders@morevi.ge>",
    shopBaseUrl: "https://morevi.ge",
    shopAlertEmails: ["ops@morevi.ge"],
    alertWebhookUrl: mockWebhook.url,
    adminBearerSecret: "test-admin-secret-phase3",
    secureCookies: false,
    initialTimeMs: 1_750_000_000_000,
    ...overrides,
  })();
  return {
    setClockMs: (ms) => raw.setClockMs(ms)(),
    advanceClockMs: (delta) => raw.advanceClockMs(delta)(),
    drainWaitUntil: () => raw.drainWaitUntil(),
    upsertProduct: (p) => raw.upsertProduct(p)(),
    addAdminEmail: (e) => raw.addAdminEmail(e)(),
    getProductStock: (pid) => raw.getProductStock(pid)(),
    getOrderBankId: (oid) => raw.getOrderBankId(oid)(),
    seedAwaitingBankOrder: (seed) => raw.seedAwaitingBankOrder(seed)(),
    latchAlertForTest: (args) => raw.latchAlertForTest(args)(),
    checkBankReceiptStatus: (bankOrderId) => raw.checkBankReceiptStatus(bankOrderId)(),
    invalidateProductsCache: (pids) => raw.invalidateProductsCache(pids)(),
    checkout: (args) => raw.checkout(args)(),
    bankCallback: (args) => raw.bankCallback(args)(),
    getOrder: (args) => raw.getOrder(args)(),
    authCode: (args) => raw.authCode(args)(),
    authVerify: (args) => raw.authVerify(args)(),
    authLogout: (args) => raw.authLogout(args)(),
    runCron: () => raw.runCron(),
    adminReady: (args) => raw.adminReady(args)(),
    adminPickup: (args) => raw.adminPickup(args)(),
    adminCancel: (args) => raw.adminCancel(args)(),
    adminSoldInShop: (args) => raw.adminSoldInShop(args)(),
    adminAlerts: (args) => raw.adminAlerts(args)(),
    generateSampleIds: () => raw.generateSampleIds(),
  };
}

beforeAll(async () => {
  rsaKeys = crypto.generateKeyPairSync("rsa", {
    modulusLength: 2048,
    publicKeyEncoding: { type: "spki", format: "pem" },
    privateKeyEncoding: { type: "pkcs8", format: "pem" },
  });

  mockBog = await startMockBogServer();
  mockResend = await startMockResendServer();
  mockWebhook = await startMockWebhookServer();
  mockVercel = await startMockWebhookServer();

  harnessMod = await import(path.join(outputEsDir, "Test.Web.ShopHarness/index.js"));
  if (fs.existsSync(path.join(serverFuncDir, "index.mjs"))) {
    const mod = await import(path.join(serverFuncDir, "index.mjs"));
    serverHandler = mod.default;
  }
});

afterAll(async () => {
  await Promise.all([
    mockBog?.close(),
    mockResend?.close(),
    mockWebhook?.close(),
    mockVercel?.close(),
  ]);
});

describe("Phase 3 primitives: SHA-256, CSPRNG IDs, AuthCookie, and CacheService", () => {
  it("matches Node crypto SHA-256 across edge lengths and Georgian UTF-8", () => {
    const samples = [
      "",
      "abc",
      "000000",
      "999999",
      "a".repeat(55),
      "a".repeat(56),
      "a".repeat(63),
      "a".repeat(64),
      "a".repeat(130),
      "ქართული ფირფიტა — Björk Homogenic 125.00 GEL",
    ];
    for (const s of samples) {
      const expected = crypto.createHash("sha256").update(s, "utf8").digest("hex");
      expect(harnessMod.sha256Utf8HexJs(s)()).toBe(expected);
    }
  });

  it("generates CSPRNG IDs, 256-bit access tokens, <=25-char order numbers, and 6-digit OTPs", async () => {
    const h = makeHarness();
    const s1 = await h.generateSampleIds();
    const s2 = await h.generateSampleIds();

    expect(s1.orderId).toMatch(/^ord_[0-9a-f]{32}$/);
    expect(s1.orderNumber).toMatch(/^MRV-[23456789ABCDEFGHJKLMNPQRSTUVWXYZ]{8}$/);
    expect(s1.orderNumber.length).toBeLessThanOrEqual(25);
    expect(s1.accessToken).toMatch(/^[0-9a-f]{64}$/);
    expect(s1.idempotencyKey).toMatch(/^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/);
    expect(s1.outboxId).toMatch(/^obx_[0-9a-f]{32}$/);
    expect(s1.loginCodeId).toMatch(/^otp_[0-9a-f]{32}$/);
    expect(s1.loginCode).toMatch(/^\d{6}$/);

    expect(s1.orderId).not.toBe(s2.orderId);
    expect(s1.accessToken).not.toBe(s2.accessToken);
    expect(s1.orderNumber).not.toBe(s2.orderNumber);
    expect(s1.idempotencyKey).not.toBe(s2.idempotencyKey);
  });

  it("parses Cookie headers and builds secure/dev Set-Cookie headers", () => {
    expect(harnessMod.parseCookiesJs("foo=bar; morevi_browser_id=brw_123; empty=; a=b=c")).toEqual([
      { name: "foo", value: "bar" },
      { name: "morevi_browser_id", value: "brw_123" },
      { name: "empty", value: "" },
      { name: "a", value: "b=c" },
    ]);

    expect(harnessMod.buildBrowserIdCookieJs({ value: "brw_abc", secure: false })).toBe(
      "morevi_browser_id=brw_abc; Max-Age=2592000; Path=/; HttpOnly; SameSite=Lax"
    );
    expect(harnessMod.buildBrowserIdCookieJs({ value: "brw_abc", secure: true })).toBe(
      "morevi_browser_id=brw_abc; Max-Age=2592000; Path=/; HttpOnly; Secure; SameSite=Lax"
    );
    expect(
      harnessMod.buildSessionCookieJs({ value: "tok_xyz", maxAgeSeconds: 3600, secure: true })
    ).toBe("morevi_session=tok_xyz; Max-Age=3600; Path=/; HttpOnly; Secure; SameSite=Lax");
    expect(harnessMod.clearSessionCookieJs({ secure: true })).toBe(
      "morevi_session=; Max-Age=0; Path=/; HttpOnly; Secure; SameSite=Lax"
    );
  });

  it("invalidates catalogue + product:<id> tags via liveCacheService", async () => {
    const h = makeHarness();
    const prevBase = process.env.VERCEL_API_BASE_URL;
    const prevToken = process.env.VERCEL_API_TOKEN;
    const prevProj = process.env.VERCEL_PROJECT_ID;
    mockVercel.received.length = 0;

    process.env.VERCEL_API_BASE_URL = mockVercel.url.replace(/\/alerts$/, "");
    process.env.VERCEL_API_TOKEN = "mock-token";
    process.env.VERCEL_PROJECT_ID = "prj_test";

    try {
      await h.invalidateProductsCache(["prod-1", "prod-2", "prod-1"]);
      expect(mockVercel.received).toHaveLength(1);
      expect(mockVercel.received[0].body.tags).toEqual(["catalogue", "product:prod-1", "product:prod-2"]);
    } finally {
      if (prevBase === undefined) delete process.env.VERCEL_API_BASE_URL;
      else process.env.VERCEL_API_BASE_URL = prevBase;
      if (prevToken === undefined) delete process.env.VERCEL_API_TOKEN;
      else process.env.VERCEL_API_TOKEN = prevToken;
      if (prevProj === undefined) delete process.env.VERCEL_PROJECT_ID;
      else process.env.VERCEL_PROJECT_ID = prevProj;
    }
  });

  it("preserves out-of-range BOG receipt amounts (> 1,000,000 GEL) without clamping so verifyPayment catches mismatch", async () => {
    const h = makeHarness();
    mockBog.setReceiptStatus("bog-huge-amount", "completed", {
      requestAmount: "1500000.00",
      transferAmount: "1500000.00",
      currency: "GEL",
    });

    const status = await h.checkBankReceiptStatus("bog-huge-amount");
    expect(status.ok).toBe(true);
    expect(status.tag).toBe("paid");
    // 1,500,000.00 GEL = 150,000,000 tetri (> Morevi.Money.maxTetri = 100,000,000), NOT clamped!
    expect(status.amountTetri).toBe(150000000);
    expect(status.currency).toBe("GEL");
  });
});

describe("Phase 3 E2E: Checkout, RSA-signed Bank Callback, Return Page, and Outbox", () => {
  it("runs checkout -> browser cookie -> retry resume -> RSA callback -> waitUntil email", async () => {
    const h = makeHarness({ secureCookies: true });
    mockBog.state.createdOrders.length = 0;
    mockResend.state.sent.length = 0;

    await h.upsertProduct({
      id: "prod-bjork",
      slug: "bjork-homogenic",
      artist: "Björk",
      title: "Homogenic",
      label: "One Little Indian",
      priceTetri: 12500,
      stock: 1,
      descriptionKa: "ვინილი",
      descriptionEn: "Vinyl",
      status: "active",
    });

    // 1. Checkout creates order, mints morevi_browser_id cookie, calls BOG
    const checkoutRes = await h.checkout({
      cookieHeader: null,
      rawBody: JSON.stringify({
        customerEmail: "buyer@example.com",
        language: "en",
        lines: [{ productId: "prod-bjork", unitPriceTetri: 12500, quantity: 1 }],
      }),
    });
    expect(checkoutRes.status).toBe(200);
    expect(getHeader(checkoutRes, "cache-control")).toBe("no-store");

    const setCookies = getHeaders(checkoutRes, "set-cookie");
    expect(setCookies).toHaveLength(1);
    expect(setCookies[0]).toMatch(/^morevi_browser_id=brw_[0-9a-f]{32}; Max-Age=2592000; Path=\/; HttpOnly; Secure; SameSite=Lax$/);
    const browserCookie = extractCookiePair(setCookies[0]);

    const checkoutBody = parseBody(checkoutRes);
    expect(checkoutBody.ok).toBe(true);
    expect(checkoutBody.result).toBe("redirect");
    expect(checkoutBody.resumed).toBe(false);
    expect(checkoutBody.paymentUrl).toMatch(/^https:\/\/pay\.bog\.mock\/checkout\/bog-order-/);
    expect(await h.getProductStock("prod-bjork")).toBe(0);
    expect(mockBog.state.createdOrders).toHaveLength(1);
    expect(mockBog.state.createdOrders[0].acceptLanguage).toBe("en");
    expect(mockBog.state.createdOrders[0].request.external_order_id).toBe(checkoutBody.orderNumber);
    expect(mockBog.state.createdOrders[0].request.purchase_units.total_amount).toBe(125);
    expect(mockBog.state.createdOrders[0].request.redirect_urls).toEqual({
      success: `https://morevi.ge/en/orders/${checkoutBody.accessToken}?reconcile=1&status=success`,
      fail: `https://morevi.ge/en/orders/${checkoutBody.accessToken}?reconcile=1&status=fail`,
    });

    // 2. Retrying checkout with the same browser cookie resumes the saved link without creating a 2nd BOG order
    const retryRes = await h.checkout({
      cookieHeader: browserCookie,
      rawBody: JSON.stringify({
        customerEmail: "buyer@example.com",
        language: "en",
        lines: [{ productId: "prod-bjork", unitPriceTetri: 12500, quantity: 1 }],
      }),
    });
    expect(retryRes.status).toBe(200);
    expect(getHeaders(retryRes, "set-cookie")).toHaveLength(0);
    const retryBody = parseBody(retryRes);
    expect(retryBody.result).toBe("redirect");
    expect(retryBody.resumed).toBe(true);
    expect(retryBody.orderId).toBe(checkoutBody.orderId);
    expect(retryBody.paymentUrl).toBe(checkoutBody.paymentUrl);
    expect(mockBog.state.createdOrders).toHaveLength(1);

    const bogOrderId = await h.getOrderBankId(checkoutBody.orderId);
    expect(bogOrderId).toBeTruthy();

    // Mark receipt paid on mock BOG
    mockBog.setReceiptStatus(bogOrderId, "completed", {
      requestAmount: "125.00",
      transferAmount: "125.00",
      currency: "GEL",
    });

    // Deliberately non-canonical JSON with Georgian UTF-8 to verify raw-byte RSA verification
    const rawWebhookBytes = new Uint8Array(
      Buffer.from(
        `{  "event" : "order_payment", "note": "ფირფიტა", "body": { "order_id": "${bogOrderId}", "order_status": { "key": "completed" } } }   \n`,
        "utf8"
      )
    );

    // 3. Missing signature -> 401 and order unchanged
    const missingSigRes = await h.bankCallback({
      signature: null,
      rawBody: rawWebhookBytes,
    });
    expect(missingSigRes.status).toBe(401);
    expect(parseBody(missingSigRes).error).toBe("missing_signature");

    // 4. Invalid signature (wrong key / tampered body) -> 401 and order unchanged
    const otherKeys = crypto.generateKeyPairSync("rsa", {
      modulusLength: 2048,
      publicKeyEncoding: { type: "spki", format: "pem" },
      privateKeyEncoding: { type: "pkcs8", format: "pem" },
    });
    const wrongSig = signCallbackPayload(rawWebhookBytes, otherKeys.privateKey);
    const badSigRes = await h.bankCallback({
      signature: wrongSig,
      rawBody: rawWebhookBytes,
    });
    expect(badSigRes.status).toBe(401);
    expect(parseBody(badSigRes).error).toBe("invalid_signature");

    const orderBeforeCallback = parseBody(
      await h.getOrder({
        token: checkoutBody.accessToken,
        reconcile: false,
        cookieHeader: null,
        authHeader: null,
      })
    );
    expect(orderBeforeCallback.order.state).toBe("awaiting_payment");

    // 5. Valid RSA-SHA256 signature -> 200 paid immediately, email flushed via waitUntil
    const validSig = signCallbackPayload(rawWebhookBytes);
    const callbackRes = await h.bankCallback({
      signature: validSig,
      rawBody: rawWebhookBytes,
    });
    expect(callbackRes.status).toBe(200);
    expect(getHeader(callbackRes, "cache-control")).toBe("no-store");
    expect(parseBody(callbackRes)).toMatchObject({
      ok: true,
      status: "paid",
      orderId: checkoutBody.orderId,
      state: "paid",
    });

    // Webhook must NOT have blocked on Resend delivery
    expect(mockResend.state.sent).toHaveLength(0);

    // Drain waitUntil -> Resend receives confirmation email with Idempotency-Key and line items
    const bgCount = await h.drainWaitUntil();
    expect(bgCount).toBe(1);
    expect(mockResend.state.sent).toHaveLength(1);

    const sentMail = mockResend.state.sent[0];
    expect(sentMail.idempotencyKey).toMatch(/^obx_[0-9a-f]{32}$/);
    expect(sentMail.body.to).toEqual(["buyer@example.com"]);
    expect(sentMail.body.subject).toContain("Order confirmed");
    expect(sentMail.body.subject).toContain(checkoutBody.orderNumber);
    expect(sentMail.body.html).toContain("Björk — Homogenic");
    expect(sentMail.body.html).toContain("125.00 GEL");
    expect(sentMail.body.html).toContain(`https://morevi.ge/en/orders/${checkoutBody.accessToken}`);

    // Replaying the same signed callback is an idempotent no-op
    const replayRes = await h.bankCallback({
      signature: validSig,
      rawBody: rawWebhookBytes,
    });
    expect(replayRes.status).toBe(200);
    expect(parseBody(replayRes).status).toBe("unchanged");
    await h.drainWaitUntil();
    expect(mockResend.state.sent).toHaveLength(1);
  });

  it("reconciles on return page GET /api/orders/$token?reconcile=1 in Georgian and blocks unauthorized access", async () => {
    const h = makeHarness();
    mockResend.state.sent.length = 0;

    await h.upsertProduct({
      id: "prod-orera",
      slug: "georgian-vinyl-demo",
      artist: "ანსამბლი ორერა",
      title: "ქართული ფირფიტა",
      label: "მელოდია",
      priceTetri: 9500,
      stock: 2,
      descriptionKa: "ქართული ჩანაწერი",
      descriptionEn: "Georgian pressing",
      status: "active",
    });

    const checkoutRes = await h.checkout({
      cookieHeader: null,
      rawBody: JSON.stringify({
        customerEmail: "ka-buyer@example.com",
        language: "ka",
        lines: [{ productId: "prod-orera", unitPrice: 9500, quantity: 1 }],
      }),
    });
    const orderInfo = parseBody(checkoutRes);
    const bogOrderId = await h.getOrderBankId(orderInfo.orderId);

    // Wrong token -> 404
    const notFound = await h.getOrder({
      token: "totally-wrong-token",
      reconcile: false,
      cookieHeader: null,
      authHeader: null,
    });
    expect(notFound.status).toBe(404);
    expect(getHeader(notFound, "cache-control")).toBe("no-store");

    // Mark paid at BOG, then simulate customer returning to order page with ?reconcile=1
    mockBog.setReceiptStatus(bogOrderId, "completed", {
      requestAmount: "95.00",
      transferAmount: "95.00",
      currency: "GEL",
    });

    const returnRes = await h.getOrder({
      token: orderInfo.accessToken,
      reconcile: true,
      cookieHeader: null,
      authHeader: null,
    });
    expect(returnRes.status).toBe(200);
    expect(getHeader(returnRes, "cache-control")).toBe("no-store");
    const returnBody = parseBody(returnRes);
    expect(returnBody.ok).toBe(true);
    expect(returnBody.order.state).toBe("paid");
    expect(returnBody.order.paymentUrl).toBeNull();
    expect(returnBody.order.totalGel).toBe("95.00");

    await h.drainWaitUntil();
    expect(mockResend.state.sent).toHaveLength(1);
    expect(mockResend.state.sent[0].body.subject).toContain("შეკვეთა დადასტურებულია");
    expect(mockResend.state.sent[0].body.html).toContain("ანსამბლი ორერა — ქართული ფირფიტა");
    expect(mockResend.state.sent[0].body.html).toContain(`https://morevi.ge/orders/${orderInfo.accessToken}`);
  });
});

describe("Phase 3 E2E: Crash Recovery, Refunds, and Alert Webhook Fallback via Cron", () => {
  it("recovers step-2 crash after grace window, reconciles payment, advances refund, and fires alert webhook when mail is down", async () => {
    const h = makeHarness();
    mockBog.state.createdOrders.length = 0;
    mockBog.state.refundRequests.length = 0;
    mockResend.state.sent.length = 0;
    mockWebhook.received.length = 0;

    await h.upsertProduct({
      id: "prod-crash",
      slug: "crash-test-lp",
      artist: "Test Artist",
      title: "Crash Recovery LP",
      label: "Morevi",
      priceTetri: 5000,
      stock: 1,
      descriptionKa: "ტესტი",
      descriptionEn: "Test",
      status: "active",
    });

    // Simulate crash between step 1 (reserved in DB) and step 2 (BOG order never created)
    await h.seedAwaitingBankOrder({
      orderId: "ord_crashed_1",
      orderNumber: "MRV-CRASH001",
      accessToken: "tok_crashed_1",
      browserId: "brw_crashed_1",
      customerEmail: "crash@example.com",
      productId: "prod-crash",
      unitPriceTetri: 5000,
      quantity: 1,
      bankIdempotencyKey: "idem-crash-recovery-1",
    });

    // Before 1-minute grace window: cron does NOT race with live checkout
    const earlyCron = await h.runCron();
    expect(earlyCron.bankOrdersRecovered).toBe(0);
    expect(await h.getOrderBankId("ord_crashed_1")).toBeNull();

    // Advance clock past 1 minute (61 seconds) -> cron recovers bank order with exact idempotency key
    h.advanceClockMs(61_000);
    const recoverCron = await h.runCron();
    expect(recoverCron.bankOrdersRecovered).toBe(1);
    const recoveredBogId = await h.getOrderBankId("ord_crashed_1");
    expect(recoveredBogId).toBeTruthy();
    expect(mockBog.state.createdOrders[0].idempotencyKey).toBe("idem-crash-recovery-1");

    // Mark BOG receipt paid -> next cron reconciles payment and flushes confirmation email
    mockBog.setReceiptStatus(recoveredBogId, "completed", {
      requestAmount: "50.00",
      transferAmount: "50.00",
      currency: "GEL",
    });
    const payCron = await h.runCron();
    expect(payCron.ordersReconciled).toBe(1);
    expect(payCron.outbox.sent).toBe(1);
    expect(mockResend.state.sent).toHaveLength(1);

    // Admin cancels paid order with restock: false -> enters refund_wanted
    const cancelRes = await h.adminCancel({
      orderId: "ord_crashed_1",
      rawBody: JSON.stringify({ restock: false }),
      cookieHeader: null,
      authHeader: "Bearer test-admin-secret-phase3",
    });
    expect(cancelRes.status).toBe(200);
    expect(parseBody(cancelRes).order.state).toBe("refund_wanted");
    expect(await h.getProductStock("prod-crash")).toBe(0);

    // Cron tick 1: requests refund at BOG with deterministic Idempotency-Key refund:<orderId>
    const refundReqCron = await h.runCron();
    expect(refundReqCron.refundsAdvanced).toBe(1);
    expect(mockBog.state.refundRequests).toEqual([
      { bogOrderId: recoveredBogId, idempotencyKey: "refund:ord_crashed_1" },
    ]);

    // Mark BOG receipt refunded -> Cron tick 2 confirms refund and sends refunded email
    mockBog.setReceiptStatus(recoveredBogId, "refunded");
    const refundDoneCron = await h.runCron();
    expect(refundDoneCron.refundsAdvanced).toBe(1);
    expect(refundDoneCron.outbox.sent).toBe(1);
    expect(mockResend.state.sent).toHaveLength(2);
    expect(mockResend.state.sent[1].body.subject).toContain("Order refunded");

    // Simulate Resend outage (HTTP 500) and verify shop alert STILL succeeds via non-email webhook fallback!
    await h.latchAlertForTest({ orderId: "ord_crashed_1", kind: "bank_wait_too_long" });
    mockResend.state.failAllWithStatus = 500;
    try {
      const alertCron = await h.runCron();
      expect(alertCron.alertsSent).toBe(1);
      expect(mockWebhook.received).toHaveLength(1);
      expect(mockWebhook.received[0].body).toMatchObject({
        event: "shop_alert",
        kind: "bank_wait_too_long",
        orderId: "ord_crashed_1",
        orderNumber: "MRV-CRASH001",
      });
    } finally {
      mockResend.state.failAllWithStatus = null;
    }

    // With mail restored, another alert fires to BOTH mail and webhook
    await h.latchAlertForTest({ orderId: "ord_crashed_1", kind: "amount_mismatch" });
    const prevMailCount = mockResend.state.sent.length;
    const bothChannelsCron = await h.runCron();
    expect(bothChannelsCron.alertsSent).toBe(1);
    expect(mockResend.state.sent.length).toBe(prevMailCount + 1);
    expect(mockResend.state.sent.at(-1).body.to).toEqual(["ops@morevi.ge"]);
    expect(mockResend.state.sent.at(-1).body.subject).toContain("[Morevi Alert]");
    expect(mockWebhook.received).toHaveLength(2);
    expect(mockWebhook.received[1].body.kind).toBe("amount_mismatch");
  });
});

describe("Phase 3 E2E: Passwordless OTP Auth & Admin Endpoints", () => {
  it("completes OTP auth lifecycle (direct email without Idempotency-Key, session cookie, logout) and enforces admin RBAC", async () => {
    const h = makeHarness();
    mockResend.state.sent.length = 0;

    await h.addAdminEmail("admin@morevi.ge");
    await h.upsertProduct({
      id: "prod-admin-1",
      slug: "admin-test-lp",
      artist: "Admin Artist",
      title: "Admin Test LP",
      label: "Morevi",
      priceTetri: 7500,
      stock: 3,
      descriptionKa: "ტესტი",
      descriptionEn: "Test",
      status: "active",
    });

    // Helper: log in an email via /api/auth/code + /api/auth/verify
    async function loginViaOtp(email) {
      const beforeCount = mockResend.state.sent.length;
      const codeRes = await h.authCode({
        rawBody: JSON.stringify({ email, language: "en" }),
      });
      expect(codeRes.status).toBe(200);
      expect(getHeader(codeRes, "cache-control")).toBe("no-store");
      expect(mockResend.state.sent.length).toBe(beforeCount + 1);

      const otpMail = mockResend.state.sent.at(-1);
      // Direct login codes MUST NOT use Idempotency-Key (never via outbox)
      expect(otpMail.idempotencyKey).toBeNull();
      const match = otpMail.body.text.match(/\b(\d{6})\b/);
      expect(match).toBeTruthy();
      const otpCode = match[1];

      // Wrong code rejected with 401
      const wrongRes = await h.authVerify({
        rawBody: JSON.stringify({ email, code: otpCode === "000000" ? "111111" : "000000" }),
      });
      expect(wrongRes.status).toBe(401);

      // Valid code issues session cookie
      const verifyRes = await h.authVerify({
        rawBody: JSON.stringify({ email, code: otpCode }),
      });
      expect(verifyRes.status).toBe(200);
      expect(getHeader(verifyRes, "cache-control")).toBe("no-store");
      const setCookies = getHeaders(verifyRes, "set-cookie");
      expect(setCookies).toHaveLength(1);
      expect(setCookies[0]).toMatch(/^morevi_session=[0-9a-f]{64}; Max-Age=2592000; Path=\/; HttpOnly; SameSite=Lax$/);

      // Reusing same code fails with 401 code_already_used
      const reuseRes = await h.authVerify({
        rawBody: JSON.stringify({ email, code: otpCode }),
      });
      expect(reuseRes.status).toBe(401);
      expect(parseBody(reuseRes).error).toBe("code_already_used");

      return {
        body: parseBody(verifyRes),
        cookie: extractCookiePair(setCookies[0]),
      };
    }

    const customerLogin = await loginViaOtp("customer@example.com");
    expect(customerLogin.body).toEqual({ ok: true, email: "customer@example.com", isAdmin: false });

    const adminLogin = await loginViaOtp("admin@morevi.ge");
    expect(adminLogin.body).toEqual({ ok: true, email: "admin@morevi.ge", isAdmin: true });

    // Create two paid orders (one for ready->pickup, one for cancel+restock) and one unpaid order (for sold-in-shop warning)
    async function createOrder(email, browserId, payIt) {
      const res = await h.checkout({
        cookieHeader: `morevi_browser_id=${browserId}`,
        rawBody: JSON.stringify({
          customerEmail: email,
          language: "en",
          lines: [{ productId: "prod-admin-1", unitPriceTetri: 7500, quantity: 1 }],
        }),
      });
      expect(res.status).toBe(200);
      const body = parseBody(res);
      if (payIt) {
        const bogId = await h.getOrderBankId(body.orderId);
        mockBog.setReceiptStatus(bogId, "completed", {
          requestAmount: "75.00",
          transferAmount: "75.00",
          currency: "GEL",
        });
        await h.getOrder({ token: body.accessToken, reconcile: true, cookieHeader: null, authHeader: null });
        await h.drainWaitUntil();
      }
      return body;
    }

    const order1 = await createOrder("customer@example.com", "brw_cust_1", true);
    const order2 = await createOrder("other@example.com", "brw_cust_2", true);
    const unpaidOrder3 = await createOrder("third@example.com", "brw_cust_3", false);
    expect(unpaidOrder3.orderId).toBeTruthy();
    expect(await h.getProductStock("prod-admin-1")).toBe(0);

    // Customer can read their OWN order by ID when logged in, but gets 404 for another customer's order ID
    const ownOrder = await h.getOrder({
      token: order1.orderId,
      reconcile: false,
      cookieHeader: customerLogin.cookie,
      authHeader: null,
    });
    expect(ownOrder.status).toBe(200);
    expect(parseBody(ownOrder).order.id).toBe(order1.orderId);

    const otherOrder = await h.getOrder({
      token: order2.orderId,
      reconcile: false,
      cookieHeader: customerLogin.cookie,
      authHeader: null,
    });
    expect(otherOrder.status).toBe(404);

    // All 5 admin endpoints reject unauthenticated callers (401) and non-admin customers (403)
    const adminCalls = [
      (auth) => h.adminReady({ orderId: order1.orderId, ...auth }),
      (auth) => h.adminPickup({ orderId: order1.orderId, ...auth }),
      (auth) => h.adminCancel({ orderId: order2.orderId, rawBody: JSON.stringify({ restock: true }), ...auth }),
      (auth) => h.adminSoldInShop({ productId: "prod-admin-1", rawBody: JSON.stringify({ quantity: 1 }), ...auth }),
      (auth) => h.adminAlerts(auth),
    ];

    for (const call of adminCalls) {
      const unauth = await call({ cookieHeader: null, authHeader: null });
      expect(unauth.status).toBe(401);
      const nonAdmin = await call({ cookieHeader: customerLogin.cookie, authHeader: null });
      expect(nonAdmin.status).toBe(403);
    }

    // Admin session succeeds: ready -> sends OrderReady email -> pickup
    const mailsBeforeReady = mockResend.state.sent.length;
    const readyRes = await h.adminReady({
      orderId: order1.orderId,
      cookieHeader: adminLogin.cookie,
      authHeader: null,
    });
    expect(readyRes.status).toBe(200);
    expect(parseBody(readyRes).order.state).toBe("ready");
    await h.drainWaitUntil();
    expect(mockResend.state.sent.length).toBe(mailsBeforeReady + 1);
    expect(mockResend.state.sent.at(-1).body.subject).toContain("ready for pickup");

    const pickupRes = await h.adminPickup({
      orderId: order1.orderId,
      cookieHeader: adminLogin.cookie,
      authHeader: null,
    });
    expect(pickupRes.status).toBe(200);
    expect(parseBody(pickupRes).order.state).toBe("picked_up");

    // Sold-in-shop while stock == 0 and unpaid online reservation exists -> warning!
    const warnSoldRes = await h.adminSoldInShop({
      productId: "prod-admin-1",
      rawBody: JSON.stringify({ quantity: 1 }),
      cookieHeader: adminLogin.cookie,
      authHeader: null,
    });
    expect(warnSoldRes.status).toBe(200);
    expect(parseBody(warnSoldRes)).toMatchObject({
      ok: true,
      result: "warn_online_reservation",
      warning: true,
      availableStock: 0,
      reservedOnline: 1,
    });

    // Cancel order2 with restock: true -> restores stock to 1, then sold-in-shop succeeds!
    const cancelRes = await h.adminCancel({
      orderId: order2.orderId,
      rawBody: JSON.stringify({ restock: true }),
      cookieHeader: adminLogin.cookie,
      authHeader: null,
    });
    expect(cancelRes.status).toBe(200);
    expect(parseBody(cancelRes).order.state).toBe("refund_wanted");
    expect(await h.getProductStock("prod-admin-1")).toBe(1);

    const soldOkRes = await h.adminSoldInShop({
      productId: "prod-admin-1",
      rawBody: JSON.stringify({ quantity: 1 }),
      cookieHeader: adminLogin.cookie,
      authHeader: null,
    });
    expect(soldOkRes.status).toBe(200);
    expect(parseBody(soldOkRes)).toMatchObject({
      ok: true,
      result: "recorded",
      warning: false,
      remainingStock: 0,
      activeOnlineReservations: 1,
    });

    // Admin alerts overview includes latched alerts and stuck orders
    await h.latchAlertForTest({ orderId: unpaidOrder3.orderId, kind: "bank_wait_too_long" });
    const alertsRes = await h.adminAlerts({
      cookieHeader: adminLogin.cookie,
      authHeader: null,
    });
    expect(alertsRes.status).toBe(200);
    const alertsBody = parseBody(alertsRes);
    expect(alertsBody.ok).toBe(true);
    expect(alertsBody.alerts).toHaveLength(1);
    expect(alertsBody.alerts[0].kind).toBe("bank_wait_too_long");
    expect(alertsBody.stuckOrders.some((o) => o.id === unpaidOrder3.orderId)).toBe(true);

    // Logout clears session cookie and invalidates session server-side
    const logoutRes = await h.authLogout({ cookieHeader: adminLogin.cookie });
    expect(logoutRes.status).toBe(200);
    expect(getHeaders(logoutRes, "set-cookie")[0]).toBe(
      "morevi_session=; Max-Age=0; Path=/; HttpOnly; SameSite=Lax"
    );

    const afterLogout = await h.adminAlerts({
      cookieHeader: adminLogin.cookie,
      authHeader: null,
    });
    expect(afterLogout.status).toBe(401);
  });
});

describe("Phase 3 Nitro Vercel build: route mounting & zero browser bundle leakage", () => {
  it("leaks zero Bank, Mail, Shop, or secret code into browser bundles", () => {
    const assetsDir = path.join(vercelOutputDir, "static/assets");
    const jsFiles = fs.readdirSync(assetsDir).filter((f) => f.endsWith(".js"));
    expect(jsFiles.length).toBeGreaterThan(0);

    const forbidden = [
      "Server.ShopAdapters",
      "Server.ShopApi",
      "Server.ShopRuntime",
      "Server.ShopQueries",
      "Server.AuthCookie",
      "Turso.Shop",
      "Turso.Migrations",
      "Turso.MigrateMain",
      "Bank.Server",
      "Mail.Server",
      "Morevi.Shop",
      "BOG_CLIENT_SECRET",
      "BOG_PUBLIC_KEY_PEM",
      "RESEND_API_KEY",
      "ADMIN_SECRET",
      "SHOP_ALERT_WEBHOOK_URL",
      "api.bog.ge",
      "api.resend.com",
      "node:crypto",
      "morevi_session",
      "morevi_browser_id",
    ];

    for (const file of jsFiles) {
      const code = fs.readFileSync(path.join(assetsDir, file), "utf8");
      for (const token of forbidden) {
        expect(code, `Found forbidden Phase 3 server token "${token}" in ${file}`).not.toContain(token);
      }
    }
  });

  it("mounts all Phase 3 API routes in the built Nitro server with Cache-Control: no-store", async () => {
    expect(serverHandler).toBeTruthy();

    const routes = [
      { method: "POST", path: "/api/checkout" },
      { method: "POST", path: "/api/bank/callback" },
      { method: "GET", path: "/api/orders/some-token" },
      { method: "POST", path: "/api/auth/code" },
      { method: "POST", path: "/api/auth/verify" },
      { method: "POST", path: "/api/auth/logout" },
      { method: "POST", path: "/api/admin/orders/ord-1/ready" },
      { method: "POST", path: "/api/admin/orders/ord-1/pickup" },
      { method: "POST", path: "/api/admin/orders/ord-1/cancel" },
      { method: "POST", path: "/api/admin/products/prod-1/sold-in-shop" },
      { method: "GET", path: "/api/admin/alerts" },
    ];

    const prevTursoUrl = process.env.TURSO_DATABASE_URL;
    delete process.env.TURSO_DATABASE_URL;
    try {
      for (const r of routes) {
        const res = await serverHandler.fetch(
          new Request(`http://localhost:3000${r.path}`, {
            method: r.method,
            headers: r.method === "POST" ? { "content-type": "application/json" } : {},
            body: r.method === "POST" ? "{}" : undefined,
          })
        );
        // Without TURSO_DATABASE_URL or a registered test backend, every Phase 3 route responds 503 with no-store
        expect(res.status, `${r.method} ${r.path}`).toBe(503);
        expect(res.headers.get("cache-control"), `${r.method} ${r.path}`).toBe("no-store");
        const body = await res.json();
        expect(body.error).toBe("shop_not_configured");
      }
    } finally {
      if (prevTursoUrl !== undefined) process.env.TURSO_DATABASE_URL = prevTursoUrl;
    }
  });

  it("executes full sandbox purchase, crash-between-steps cron recovery, and admin OTP flow against real sqld through Nitro", async () => {
    const getFreePort = () =>
      new Promise((resolve, reject) => {
        const s = net.createServer();
        s.listen(0, "127.0.0.1", () => {
          const { port } = s.address();
          s.close(() => resolve(port));
        });
        s.on("error", reject);
      });

    const waitForSqld = async (url) => {
      for (let i = 0; i < 60; i++) {
        try {
          const res = await fetch(`${url}/health`);
          if (res.ok) return;
        } catch {
          // retry
        }
        await new Promise((r) => setTimeout(r, 100));
      }
      throw new Error(`sqld at ${url} did not become healthy`);
    };

    const sqldDir = fs.mkdtempSync(path.join(os.tmpdir(), "morevi-shop-e2e-sqld-"));
    const port = await getFreePort();
    const sqldBin = path.join(repoRoot, ".tools/bin/sqld");
    const sqldProc = spawn(sqldBin, ["--db-path", sqldDir, "--http-listen-addr", `127.0.0.1:${port}`], {
      stdio: "ignore",
    });
    const sqldUrl = `http://127.0.0.1:${port}`;

    const envKeys = [
      "TURSO_DATABASE_URL",
      "TURSO_AUTH_TOKEN",
      "SHOP_BASE_URL",
      "BOG_CLIENT_ID",
      "BOG_CLIENT_SECRET",
      "BOG_AUTH_URL",
      "BOG_API_BASE_URL",
      "BOG_CALLBACK_URL",
      "BOG_SUCCESS_URL",
      "BOG_FAIL_URL",
      "BOG_PUBLIC_KEY_PEM",
      "RESEND_API_KEY",
      "RESEND_API_BASE_URL",
      "MAIL_FROM",
      "SHOP_ALERT_EMAILS",
      "SHOP_ALERT_WEBHOOK_URL",
      "SHOP_PICKUP_NOTE_KA",
      "SHOP_PICKUP_NOTE_EN",
      "CRON_SECRET",
      "ADMIN_SECRET",
    ];
    const savedEnv = Object.fromEntries(envKeys.map((k) => [k, process.env[k]]));

    const waitUntilPromises = [];
    const reqCtxSymbol = Symbol.for("@vercel/request-context");
    const prevCtx = globalThis[reqCtxSymbol];
    globalThis[reqCtxSymbol] = {
      get: () => ({
        waitUntil: (p) => waitUntilPromises.push(p),
      }),
    };

    const drainWaitUntil = async () => {
      while (waitUntilPromises.length > 0) {
        const batch = waitUntilPromises.splice(0, waitUntilPromises.length);
        await Promise.all(batch);
      }
    };

    try {
      await waitForSqld(sqldUrl);

      // Run the real CLI migration script against local sqld
      execFileSync(path.join(repoRoot, "scripts/migrate"), [], {
        cwd: repoRoot,
        env: { ...process.env, TURSO_DATABASE_URL: sqldUrl, TURSO_AUTH_TOKEN: "" },
        stdio: "pipe",
      });

      // Seed 1 product (stock = 2) and 1 admin user directly in sqld
      const conn = tursoConnect({ url: sqldUrl, authToken: "" });
      const nowMs = Date.now();
      await conn.batch(
        [
          {
            sql: `INSERT INTO products (id, slug, artist, title, label, price_tetri, stock, description_ka, description_en, status, created_at, updated_at)
                  VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, 'active', ?10, ?10)`,
            args: ["lp-full-1", "bjork-homogenic", "Björk", "Homogenic", "One Little Indian", 8500, 2, "ვინილი", "180g LP", nowMs],
          },
          {
            sql: "INSERT INTO admins (email) VALUES (?1)",
            args: ["admin-full@morevi.ge"],
          },
        ],
        "immediate"
      );

      process.env.TURSO_DATABASE_URL = sqldUrl;
      process.env.TURSO_AUTH_TOKEN = "";
      process.env.SHOP_BASE_URL = "https://morevi.ge";
      process.env.BOG_CLIENT_ID = "full-bog-client";
      process.env.BOG_CLIENT_SECRET = "full-bog-secret";
      process.env.BOG_AUTH_URL = mockBog.authUrl;
      process.env.BOG_API_BASE_URL = mockBog.baseUrl;
      process.env.BOG_CALLBACK_URL = "https://morevi.ge/api/bank/callback";
      delete process.env.BOG_SUCCESS_URL;
      delete process.env.BOG_FAIL_URL;
      process.env.BOG_PUBLIC_KEY_PEM = rsaKeys.publicKey;
      process.env.RESEND_API_KEY = "re_full_test_key";
      process.env.RESEND_API_BASE_URL = mockResend.baseUrl;
      process.env.MAIL_FROM = "Morevi <orders@morevi.ge>";
      process.env.SHOP_ALERT_EMAILS = "ops@morevi.ge";
      process.env.SHOP_ALERT_WEBHOOK_URL = mockWebhook.url;
      process.env.SHOP_PICKUP_NOTE_KA = "თბილისი, რუსთაველის 10 (12:00-20:00)";
      process.env.SHOP_PICKUP_NOTE_EN = "10 Rustaveli Ave, Tbilisi (12:00-20:00)";
      process.env.CRON_SECRET = "full-cron-secret";
      process.env.ADMIN_SECRET = "full-admin-secret";

      // 1. Checkout through real Nitro + real sqld + mock BOG
      const checkoutRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/checkout", {
          method: "POST",
          headers: { "content-type": "application/json" },
          body: JSON.stringify({
            customerEmail: "buyer-full@morevi.ge",
            language: "en",
            lines: [{ productId: "lp-full-1", unitPriceTetri: 8500, quantity: 1 }],
          }),
        })
      );
      expect(checkoutRes.status).toBe(200);
      expect(checkoutRes.headers.get("cache-control")).toBe("no-store");
      const browserCookie = extractCookiePair(checkoutRes.headers.get("set-cookie"));
      expect(browserCookie).toMatch(/^morevi_browser_id=brw_/);
      const checkoutBody = await checkoutRes.json();
      expect(checkoutBody).toMatchObject({ ok: true, result: "redirect", resumed: false });
      expect(checkoutBody.paymentUrl).toContain("https://pay.bog.mock/checkout/");

      // Resuming with same browser cookie returns saved link without creating another bank order
      const resumeRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/checkout", {
          method: "POST",
          headers: { "content-type": "application/json", cookie: browserCookie },
          body: JSON.stringify({
            customerEmail: "buyer-full@morevi.ge",
            language: "en",
            lines: [{ productId: "lp-full-1", unitPriceTetri: 8500, quantity: 1 }],
          }),
        })
      );
      expect(resumeRes.status).toBe(200);
      expect(await resumeRes.json()).toMatchObject({
        ok: true,
        result: "redirect",
        orderId: checkoutBody.orderId,
        paymentUrl: checkoutBody.paymentUrl,
        resumed: true,
      });

      // 2. Real RSA-2048 signed BOG webhook callback -> Paid + waitUntil confirmation email
      const bogRow = await conn.batch(
        [{ sql: "SELECT bank_order_id FROM orders WHERE id = ?1", args: [checkoutBody.orderId] }],
        "read"
      );
      const bogOrderId = bogRow[0].rows[0].bank_order_id;
      mockBog.setReceiptStatus(bogOrderId, "completed", { transferAmount: "85.00", currency: "GEL" });

      const mailsBefore = mockResend.state.sent.length;
      const rawCb = Buffer.from(
        `{  "event": "order_payment", "note": "ფირფიტა", "body": { "order_id": "${bogOrderId}", "order_status": { "key": "completed" } } }  \n`,
        "utf8"
      );
      const cbSig = signCallbackPayload(rawCb);
      const cbRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/bank/callback", {
          method: "POST",
          headers: { "content-type": "application/json", "callback-signature": cbSig },
          body: rawCb,
        })
      );
      expect(cbRes.status).toBe(200);
      expect(await cbRes.json()).toMatchObject({ ok: true, status: "paid", state: "paid" });
      await drainWaitUntil();
      expect(mockResend.state.sent.length).toBe(mailsBefore + 1);
      const confirmMail = mockResend.state.sent.at(-1);
      expect(confirmMail.idempotencyKey).toBeTruthy();
      expect(confirmMail.body.text).toContain("Björk — Homogenic");
      expect(confirmMail.body.text).toContain("85.00 GEL");
      expect(confirmMail.body.text).toContain("10 Rustaveli Ave, Tbilisi (12:00-20:00)");

      // 3. Return page lookup via accessToken
      const orderRes = await serverHandler.fetch(
        new Request(`http://localhost:3000/api/orders/${checkoutBody.accessToken}?reconcile=1`)
      );
      expect(orderRes.status).toBe(200);
      expect((await orderRes.json()).order.state).toBe("paid");

      // 4. Simulate crash between step 1 & step 2 (awaiting_bank_order >1 min old) -> /api/cron recovers it!
      const stuckCreatedAt = Date.now() - 120_000;
      await conn.batch(
        [
          {
            sql: `INSERT INTO orders (
                    id, order_number, access_token, browser_id, customer_email,
                    language, fulfilment, total_tetri, bank_idempotency_key,
                    bank_order_id, payment_url, state, refund_reason, refund_state,
                    alert_refund_refused, alert_email_failed, alert_amount_mismatch, alert_bank_wait_too_long,
                    created_at, unpaid_browser_id
                  ) VALUES (
                    'ord-crashed-1', 'MRV-CRASH1', 'tok-crash-1', 'brw-crash-1', 'crash@morevi.ge',
                    'ka', 'pickup', 8500, 'ikey-crash-1',
                    NULL, NULL, 'awaiting_bank_order', '', '', 0, 0, 0, 0, ?1, 'brw-crash-1'
                  )`,
            args: [stuckCreatedAt],
          },
          {
            sql: "INSERT INTO order_lines (order_id, product_id, unit_price_tetri, current_price_tetri, quantity) VALUES ('ord-crashed-1', 'lp-full-1', 8500, 8500, 1)",
            args: [],
          },
          {
            sql: "UPDATE products SET stock = stock - 1 WHERE id = 'lp-full-1'",
            args: [],
          },
        ],
        "immediate"
      );

      const cronRes1 = await serverHandler.fetch(
        new Request("http://localhost:3000/api/cron", {
          method: "POST",
          headers: { authorization: "Bearer full-cron-secret" },
        })
      );
      expect(cronRes1.status).toBe(200);
      const cronBody1 = await cronRes1.json();
      expect(cronBody1.ok).toBe(true);
      expect(cronBody1.shopCron.bankOrdersRecovered).toBe(1);
      await drainWaitUntil();

      const recoveredRow = await conn.batch(
        [{ sql: "SELECT state, bank_order_id FROM orders WHERE id = 'ord-crashed-1'", args: [] }],
        "read"
      );
      expect(recoveredRow[0].rows[0].state).toBe("awaiting_payment");
      const crashedBogId = recoveredRow[0].rows[0].bank_order_id;
      expect(crashedBogId).toBeTruthy();

      // Mark recovered order paid -> second cron tick reconciles & delivers confirmation email
      mockBog.setReceiptStatus(crashedBogId, "completed", { transferAmount: "85.00", currency: "GEL" });
      const cronRes2 = await serverHandler.fetch(
        new Request("http://localhost:3000/api/cron", {
          method: "POST",
          headers: { authorization: "Bearer full-cron-secret" },
        })
      );
      expect(cronRes2.status).toBe(200);
      const cronBody2 = await cronRes2.json();
      expect(cronBody2.shopCron.ordersReconciled).toBe(1);
      expect(cronBody2.shopCron.outbox.sent).toBe(1);
      await drainWaitUntil();

      // 5. Full OTP login + admin ready/pickup/alerts + logout through Nitro + real sqld
      const mailsBeforeOtp = mockResend.state.sent.length;
      const codeRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/auth/code", {
          method: "POST",
          headers: { "content-type": "application/json" },
          body: JSON.stringify({ email: "admin-full@morevi.ge", language: "en" }),
        })
      );
      expect(codeRes.status).toBe(200);
      expect(mockResend.state.sent.length).toBe(mailsBeforeOtp + 1);
      const otpMail = mockResend.state.sent.at(-1);
      expect(otpMail.idempotencyKey).toBeNull();
      const otpMatch = otpMail.body.text.match(/\b(\d{6})\b/);
      expect(otpMatch).toBeTruthy();

      const verifyRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/auth/verify", {
          method: "POST",
          headers: { "content-type": "application/json" },
          body: JSON.stringify({ email: "admin-full@morevi.ge", code: otpMatch[1] }),
        })
      );
      expect(verifyRes.status).toBe(200);
      expect(await verifyRes.json()).toEqual({ ok: true, email: "admin-full@morevi.ge", isAdmin: true });
      const adminCookie = extractCookiePair(verifyRes.headers.get("set-cookie"));

      const mailsBeforeReady = mockResend.state.sent.length;
      const readyRes = await serverHandler.fetch(
        new Request(`http://localhost:3000/api/admin/orders/${checkoutBody.orderId}/ready`, {
          method: "POST",
          headers: { cookie: adminCookie },
        })
      );
      expect(readyRes.status).toBe(200);
      expect((await readyRes.json()).order.state).toBe("ready");
      await drainWaitUntil();
      expect(mockResend.state.sent.length).toBe(mailsBeforeReady + 1);

      const pickupRes = await serverHandler.fetch(
        new Request(`http://localhost:3000/api/admin/orders/${checkoutBody.orderId}/pickup`, {
          method: "POST",
          headers: { cookie: adminCookie },
        })
      );
      expect(pickupRes.status).toBe(200);
      expect((await pickupRes.json()).order.state).toBe("picked_up");

      const alertsRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/admin/alerts", {
          headers: { cookie: adminCookie },
        })
      );
      expect(alertsRes.status).toBe(200);
      expect((await alertsRes.json()).ok).toBe(true);

      const logoutRes = await serverHandler.fetch(
        new Request("http://localhost:3000/api/auth/logout", {
          method: "POST",
          headers: { cookie: adminCookie },
        })
      );
      expect(logoutRes.status).toBe(200);
      const afterLogout = await serverHandler.fetch(
        new Request("http://localhost:3000/api/admin/alerts", {
          headers: { cookie: adminCookie },
        })
      );
      expect(afterLogout.status).toBe(401);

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

# Morevi Web (`apps/web`) — Phase 0b Walking Skeleton

TanStack Start + PureScript + Nitro 3 (`vercel` preset, region `dub1`) + Turso (`@tursodatabase/serverless`) walking skeleton.

## Routes & Endpoints

| Path | Purpose |
| :--- | :--- |
| `/` & `/en` | Bilingual catalogue page from one route tree (`TanStack.Router.Locale`); loader calls public `GET` server function `getCatalogue` (reads Turso, never reads cookies, sets `Vercel-CDN-Cache-Control`, `Cache-Control: public, max-age=0, must-revalidate`, `Vercel-Cache-Tag: catalogue` only after data succeeds). |
| `/records/$slug` & `/en/records/$slug` | Bilingual product page; sets `Vercel-Cache-Tag: record-<slug>,catalogue` on hit, or returns HTTP 404 with short TTL (`s-maxage=60`) and `Vercel-Cache-Tag: catalogue` on miss. |
| `POST /api/turso-check` | Guarded by `Authorization: Bearer $CRON_SECRET`. Initializes skeleton tables, verifies `PRAGMA foreign_keys` enforcement (live FK violation returns `ForeignKey`), and verifies FTS5 diacritics (`bjor*` -> `Björk`) and Georgian (`ქართული`) search. |
| `GET /api/turso-check` | Read-only Turso status check (no writes). |
| `POST /api/webhook` | Reads exact raw request bytes (`readApiRequestBytes`) without JSON parsing, returns exact `byteLength` and SHA-256 hex digest, and verifies `x-webhook-signature` HMAC-SHA256 when `WEBHOOK_SECRET` is configured. |
| `GET` / `POST /api/cron` | Guarded by `Authorization: Bearer $CRON_SECRET`. Schedules post-response Turso write via `@vercel/functions` `waitUntil`, and invalidates cache tags via Vercel's `POST /v1/edge-cache/invalidate-by-tags` when `?invalidate=tag1,tag2` is passed. (`?inspect=1` lists recent `waitUntil` runs.) |
| `GET /api/image-check` | Resizes a 64x64 RGBA buffer to 32x32 WebP via `sharp` to verify native image processing inside Nitro's Vercel bundle. |

## Environment Variables

Configure these on the test Vercel project (region `dub1` / Dublin) connected to the Ireland Turso Cloud database (`aws-eu-west-1`):

| Variable | Required | Description |
| :--- | :--- | :--- |
| `TURSO_DATABASE_URL` | Yes | Turso Cloud URL, e.g. `libsql://<db>-<org>.aws-eu-west-1.turso.io` (or `http://127.0.0.1:<port>` for local `sqld`). |
| `TURSO_AUTH_TOKEN` | Yes (Cloud) | Turso database auth token (empty string for local `sqld`). |
| `CRON_SECRET` | Yes | Shared bearer secret protecting `/api/cron` and `POST /api/turso-check`. Vercel automatically sends `Authorization: Bearer $CRON_SECRET` on scheduled cron invocations. |
| `WEBHOOK_SECRET` | Optional | Shared HMAC-SHA256 secret checked against `x-webhook-signature` on `POST /api/webhook`. |
| `VERCEL_API_TOKEN` | For tag invalidation | Vercel access token used by `/v1/edge-cache/invalidate-by-tags`. |
| `VERCEL_PROJECT_ID` | For tag invalidation | Vercel project ID or name (`projectIdOrName`). |
| `VERCEL_TEAM_ID` | Optional | Vercel team ID (`teamId`) if the project belongs to a team. |
| `VERCEL_CACHE_TARGET` | Optional | Cache target for tag invalidation (defaults to `production`). |
| `VITE_SITE_ORIGIN` | Optional | Public origin for canonical and `hreflang` links (defaults to `https://morevi.ge`). |

## Local Verification

```sh
pnpm run setup
pnpm format:check
pnpm build
pnpm prove
pnpm test
pnpm --filter @morevi/web build
pnpm --filter @morevi/web test
```

To run the integration test suite directly against Turso Cloud instead of local `sqld`:

```sh
TURSO_DATABASE_URL="libsql://..." TURSO_AUTH_TOKEN="..." pnpm --filter @morevi/web test
```

## Deploying to the Test Vercel Project + Ireland Turso DB

1. Create the Ireland Turso database:

   ```sh
   turso db create morevi-test --location dub
   turso db show morevi-test --url
   turso db tokens create morevi-test
   ```

2. Link the test Vercel project from `apps/web` and set the environment variables above in Vercel Project Settings (or via `vercel env add`):

   ```sh
   cd apps/web
   vercel link
   ```

3. Build and deploy the prebuilt Build Output API artifact (`.vercel/output`).

   **Important (`sharp` native binary):** Build on **Linux `x86_64`** (e.g. GitHub Actions `ubuntu-24.04`) when using `--prebuilt` so Nitro traces `@img/sharp-linux-x64` + `@img/sharp-libvips-linux-x64` to match Vercel's Node.js 26 Linux runtime (see findings below).

   ```sh
   pnpm run setup
   pnpm --filter @morevi/web build
   vercel deploy --prebuilt --prod --cwd apps/web
   ```

4. Post-deploy smoke checks:

   ```sh
   export APP_URL="https://<your-test-project>.vercel.app"
   export CRON_SECRET="<same-secret>"

   # 1. Seed sample records and verify PRAGMA foreign_keys + FTS5 on Turso Cloud
   curl -fsS -X POST -H "Authorization: Bearer $CRON_SECRET" "$APP_URL/api/turso-check"

   # 2. Check bilingual cached pages + Vercel CDN headers + 404 short TTL
   curl -i "$APP_URL/"
   curl -i "$APP_URL/en"
   curl -i "$APP_URL/records/bjork-homogenic"
   curl -i "$APP_URL/records/does-not-exist"

   # 3. Check raw-body webhook
   curl -fsS -X POST -H "Content-Type: application/json" --data-binary '{  "raw": true } ' "$APP_URL/api/webhook"

   # 4. Check cron auth, waitUntil, and CDN tag invalidation
   curl -fsS -H "Authorization: Bearer $CRON_SECRET" "$APP_URL/api/cron?note=deploy-check&invalidate=catalogue"
   curl -fsS -H "Authorization: Bearer $CRON_SECRET" "$APP_URL/api/cron?inspect=1"

   # 5. Check sharp image resizing on Vercel
   curl -fsS "$APP_URL/api/image-check"
   ```

Note: `apps/web/vite.config.ts` currently schedules `/api/cron` daily (`0 0 * * *`) so it deploys cleanly on Vercel's free Hobby plan. Once on Vercel Pro, update the cron schedule to `* * * * *` (every minute).

## `sharp` Bundling Findings

- **Nitro 3 (`3.0.261221-rc`) `vercel` preset:** Nitro traces `sharp` (`0.35.6`) and its native `@img/sharp-*` / `@img/sharp-libvips-*` packages cleanly into `.vercel/output/functions/__server.func/node_modules/` with zero extra Vite/Nitro config, and `/api/image-check` resizes a 64x64 image to 32x32 WebP locally from the built `.vercel/output` function.
- **Cross-OS caveat for `--prebuilt`:** Nitro traces the builder machine's native binaries (`@img/sharp-darwin-arm64` when built on Apple Silicon macOS). Deploying `--prebuilt` from macOS to Vercel Linux will fail to load the macOS `.node` binary; prebuilt deploys with `sharp` must be built on Linux `x86_64` (matching CI's `ubuntu-24.04` runner and Vercel's default `x86_64` function architecture).
- **PureScript compiler fork (`de15056e`) note:** `import npm "sharp"` typechecks `Sharp.default`, `.resize(...)`, and `.webp()`, but rejects `toBuffer()` (`Promise<Buffer<ArrayBuffer>>`) and `toFile()` (`Promise<OutputInfo>`, whose `Channels` field is a 4-way union `1 | 2 | 3 | 4`). `Server.Image` therefore uses a minimal reviewed JS FFI (`src/Server/Image.js`), allowed via `strict: { allow: ["Server.Image"] }` while remaining blocked from browser bundles by the `Server.*` import-protection rule.

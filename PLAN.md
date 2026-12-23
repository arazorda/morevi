# Morevi

Replace the WordPress shop at morevi.ge with a PureScript one: catalogue, cart, card payments
through Bank of Georgia, pickup, profile, emails, and import from Discogs collections, in Georgian
and English. It is also the first real test of `purescript-prove`,
`purescript-react-tanstack-start` and the `react-basic-dom` fork, which we change where they
fall short.

Backend first, with proofs. Frontend after.

## Decided

| | |
|---|---|
| Hosting | Vercel, with the Turso database in the same region |
| Compiler | Your fork of `purs`, for npm packages without handwritten JavaScript |
| Bank | Bank of Georgia |
| Delivery | Pickup for now, made so that deliveries can be added |
| Languages | Georgian and English |
| Old data | Customers and orders move over |
| Login | A code sent by email. No passwords. Buying without an account works too |

## What I measured

On this Mac, on 2026-12-22, in throwaway projects. `sqld` is the server of libSQL, the engine
that Turso Cloud uses by default.

| Question | Result |
|---|---|
| Do your packages work together? | Yes. One spago workspace on registry 87.6.0 builds, and `purs-prove` runs in it |
| Does your Start package work on Vercel? | It builds with Nitro's `vercel` preset, and the function it makes renders pages and reads a raw webhook body when run here. Not deployed yet |
| Does it work with your compiler fork? | Yes. A route with `import npm "@tursodatabase/serverless"` built for Vercel, and the function read from `sqld`. None of the driver got into the browser's files |
| Can one batch be a whole purchase? | Yes. 20 buyers at once, one copy: 1 bought, 19 failed on `CHECK (stock >= 0)` and left nothing behind |
| Do writers get in each other's way? | They queue. 100 batches at once all succeeded |
| What does an open transaction do? | **It stops every other write.** One that is abandoned did so for 5 seconds, until the server ended it |
| Which driver? | `@tursodatabase/serverless` 1.4.1. **Without a mode, its `batch` isn't atomic:** a failing one kept its first insert. With one, it is |
| How long does server rendering take? | 0.11 to 0.13 ms for the example app's small pages |
| How much JavaScript does the example send? | 126 KB gzipped over all its chunks, most of it `react-dom` and the TanStack router |
| Can the CDN keep what we send? | A `GET` server function's cache headers reach both its own answer and the page rendered with it, 404 pages too. Tried with Nitro here, not on Vercel's CDN |
| Is search good enough in the database? | Yes. SQLite's FTS5 finds "Björk" when asked for "bjor", and finds Georgian words. A plain `LIKE` over 20,000 records takes 3 ms |
| Are foreign keys enforced? | By `sqld`, yes. Turso Cloud to be checked |
| Can checks run on `purs-backend-es` output? | At first it reported a wrong claim as `checked`. Fixed in `purescript-prove` since |

## Hosting

- **Region: Dublin**, `dub1` on Vercel, as the Turso database is in Ireland, `aws-eu-west-1`. Vercel's
  default is Washington, so it has to be set.
- **Database engine:** Turso Cloud's default, libSQL. The new engine is an opt-in beta there. The
  driver talked to `sqld` without trouble, so changing later should stay within one package.
- **Vercel's free plan at first, Pro ($20 a month) before phase 5 (if using Vercel Blob for the
  WordPress photo import) and certainly before selling.** Their
  [terms](https://vercel.com/legal/terms) allow the free one only for "personal or non-commercial use".
  It also runs jobs once a day, and we need one every minute. Until Pro, our tests call the job's address
  themselves.
- **CI builds, proves and deploys.** Vercel gets the finished build, so nothing goes live that didn't
  pass, and it needs no PureScript or Lean.
- **A second Vercel project for testing**, with its own database and the bank's sandbox. Preview
  deployments won't do: Vercel runs jobs only in production, and its Deployment Protection can keep the
  bank's callbacks out of previews.
- **CI changes the database's schema before it deploys**, and the version that is still running has to
  work with the new schema. So removing a column takes two deploys.
- The jobs' address asks for `CRON_SECRET`, as anyone can call it.
- Nitro 3 is a release candidate, so we pin its version.

## The database

Functions run in many copies at once and can stop at any point. So:

**Every write is one batch.** It is one request, all of it happens or none, and no lock is
held while we wait for the network. There are no interactive transactions, and our binding doesn't
offer them, nor a batch without a mode.

A batch can't look at a result and decide, so the rules are in the SQL:

- To stop everything, a constraint fails. `CHECK (stock >= 0)` means that nobody buys what isn't there.
- To do something only once, a statement names the state that it expects. Marking an order paid only
  touches one that is waiting for payment, so a second time does nothing.

Each request to the database is a trip over the network, so a page gets all it needs in one.

Time is in milliseconds and has its own type, as it doesn't fit in an `Int`. We test that values
above 2³¹ bind and come back as SQLite `INTEGER` in `STRICT` tables, not `REAL`.

## Server functions, and server rendering

Both, with one path for data: **a route's loader calls a server function, which calls the shop.**
During server rendering that is a call in the same process, and when navigating it is one request.

- A server function only checks its input, finds the session and calls the shop. No rules live
  there, so the backend knows nothing of TanStack and can be built and proved first.
- **Catalogue and product pages** are the same for everyone, so Vercel's CDN keeps them, and also the
  answers of their server functions, which have to be `GET` for that. Otherwise only the first page of
  a visit would come from the CDN. We set `Vercel-CDN-Cache-Control` for the edge and
  `Cache-Control: public, max-age=0, must-revalidate` for browsers, so tag invalidation takes effect
  at once.
- **Tags:** a product page has its product's tag, and lists have `catalogue`. A list can't be tagged by
  its products, as a new one isn't in it yet, and 128 tags is the limit. We invalidate both when a product
  changes or sells. Pages also expire by themselves, in case a function dies before it does that.
  `404` responses use a short TTL (or the `catalogue` tag) so newly published records and redirects
  aren't hidden behind a cached 404.
- **Their loaders never read the session or set cookies** (including the browser id used at checkout).
  A page shares its response with the functions called for it, so one customer's data could be kept
  for all. The browser fills in the cart count.
- Cache headers are set last, once the data is there, so that errors aren't kept.
- **Cart, checkout and profile** are rendered per request and never cached.
- **Bank callbacks** are API routes, because we need the raw body to verify the signature.

Most visits then don't reach the function or the database. What is left to feel is JavaScript and
images, so that is where the performance work goes.

## Layout

| | |
|---|---|
| `packages/core` | Pure: money, cart, order states, reading Discogs notes |
| `packages/shop` | What the shop does, in `Aff`, given a record of services |
| `packages/turso` | Driver binding, migrations, and the services made from SQL |
| `packages/bank`, `mail`, `discogs` | HTTP clients |
| `packages/proofs` | Theorems and checks. Nothing imports it |
| `apps/web` | TanStack Start |

`shop` never imports the driver. Checks need that too: with unknown JavaScript loaded, `purs-prove`
has to try every order, which can be a thousand times as many.

## Buying

1. One batch takes the stock and saves the order, with the prices the customer saw and a key for the
   bank. It fails if a price has changed, a record is gone, or this browser has another unpaid order.
2. We create the bank's order with that key as its `Idempotency-Key`, save its id and payment link if
   none are saved yet, and redirect to the link that is saved.
3. The callback, the page the customer returns to, and a job every minute all do the same thing: ask
   the bank for the status and apply it in one batch. The amount and currency have to be the order's.
4. If it is paid, that batch also puts the email in an outbox. If it is rejected, it gives the stock
   back.
5. We send what is in the outbox after answering, with Vercel's `waitUntil`, and the job sends what was
   missed. An email may go out twice but is never lost.

**Only the bank's answer gives stock back, never our own timer.** Otherwise a slow payment can
arrive for a record that was sold to somebody else. The bank's order expires after 15 minutes
unless we say otherwise, and is then rejected.

**If we stop between 1 and 2,** the order has no bank id. Once an order has waited without one for a
minute (so the job never races with a live checkout using the same key), the job repeats step 2 with
the same key until the bank answers. The customer never got a payment link, so nobody can have paid,
and the order expires like any other. We give the stock back at once only on a definitive refusal to
create the order, never on `401`, `403`, `408`, `409`, `429` or `5xx`.

**Coming back to pay.** The customer's own unpaid order holds the record, so their next try would
find it gone. We show "continue paying" with the saved link instead—or run step 2 on demand if the
link wasn't saved yet. The bank documents no way to cancel an unpaid order, so changing it means
waiting until it expires.

**Refunds** are for a payment that arrives after a rejection when the record is gone, and for an admin
who cancels a paid order. The bank only confirms that it got the request, and gives the result later.
So a refund is wanted, then requested, then done or refused, and the job moves it on, with a key of its
own. A late payment's refund never adds stock, as that order holds none. An admin says whether the
record goes back on sale.

**Outbox.** A sender claims emails for a few minutes, so that two don't often send the same one. After
several failures it stops trying.

**The shop is alerted** when a refund is refused, an email can't be sent, an amount doesn't match,
or an order waits for the bank for an hour. Each alert is recorded so the 1-minute job sends it
once, and stuck orders and failed emails also show on the admin page (plus an optional non-email
webhook) in case the email provider itself is down.

The bank doesn't document whether it repeats callbacks, or which statuses are final. Vercel says that
jobs can be missed or run twice. So nothing depends on any of these running exactly once.

### Pickup, and deliveries later

An order has a `Fulfilment`, which for now is only `Pickup`. The total is the lines plus what
fulfilment costs, which is 0 for pickup. A delivery becomes a second constructor with an address and
a price, and the compiler lists each place that has to handle it.

After payment an order goes from paid to ready, with an email, to picked up.

### Languages

Georgian is at `/` and English at `/en`. All text is in one record type with a value per language, so
a missing translation doesn't compile. Artist, title, label and tracks have one text, as on the
record, and only our own descriptions can be in both. An order remembers its language for emails and for
the bank's page, which has both.

### Who can see and do what

- **Login codes** are sent directly and not through the outbox. We store them hashed, and they work
  once, for 10 minutes and 5 tries.
- **Limits:** Login-code requests and checkouts are fixed-path API routes so Vercel's firewall can
  limit them by IP address once on Pro (TanStack Start server functions use hashed `/_serverFn/`
  paths, and Hobby allows only one rate-limit rule). The database limits codes by email.
- **An order's page** opens with a random token from its link, or for its customer when logged in. The order
  number is short and readable. The bank shows its first 25 characters, and it opens nothing.
- **The cart** is in the browser. The server checks prices and stock when buying.
- **Admins** log in the same way and are on a list in the database.
- **"Sold in the shop"** warns when somebody is paying for that record online.

## What we prove

**Theorems, for all inputs**
- An order's total is the sum of its lines and its fulfilment. Money is `Int` tetri with limits, as
  `Int` wraps.
- Reading a price back from how we print it gives the same price.
- No action takes a paid order back to unpaid, or a refunded one back to paid.

**Checks, in every order, in several functions at once, with crashes anywhere**
- The last copy is sold once, whoever asks at the same time.
- Who pays gets the record or a refund, and pays once.
- Callbacks that come twice, or before we saved the bank's id, change nothing.
- Stock, plus what is reserved, plus what is sold, stays the same, unless an admin changes it.
- A refund is paid once, and adds stock only if an admin said so.
- Every paid order gets its email, or the shop is told.

**State machine**
- Every order ends up picked up, rejected, refunded or reported to the shop, as long as the bank answers at
  some point and customers come. This starts before the bank knows of the order.

SQL itself isn't proved. The same cases run against `sqld` in tests, and once against Turso Cloud.

## The compiler

We use the fork at https://github.com/arazorda/purescript, branch `lazy-imports`, commit `4289dd39`. It
checks calls to npm packages (including `sharp`, `@tursodatabase/serverless`, `@vercel/functions`,
and `node:crypto`) against their TypeScript types and generates the JavaScript.

`scripts/bin/purs` is that compiler with the option it needs to check npm imports. With that folder on
the `PATH`, Spago, your Vite plugin and editors work without knowing about it. `scripts/build` then
runs `purs-backend-es`, and copies the generated JavaScript to its output, as it only knows
handwritten files.

What follows from it:

- **npm imports stay in `turso`, `bank`, `mail`, `discogs` and `apps/web`.** `proofs`
  only needs `core` and `shop`, so checks stay free of unknown JavaScript.
- **Modules with npm imports for the server are called `*.Server`.** Your Vite plugin refuses to put
  those in the browser's files.
- **Rows come back as `Foreign`.** The compiler checks our calls, not the rows, so `turso` decodes them.
- **CI builds the fork for Linux** once per commit and keeps it in its cache. GitHub drops what isn't
  used for a week, and then it is built again.
- **Turso's `"read"` mode doesn't stop writes.** Our types do: `read` takes no batch that has an
  `execute` in it.

## purescript-prove

Morevi uses commit `0cf6b25`, which has the two things we needed plus subsequent Lean (`claim`,
`JSInt`/array-bounds soundness, bounded `Int`/`Char` case splitting, per-theorem caching), concurrent
(Source-DPOR, `requestUnreliably`, `partition`), Turso-model (`RETURNING`, `upsert`, FK delete actions,
`outside`), and state-machine fixes:

1. **A model of Turso**, `prove-turso`: batches that happen completely or not at all, compared with
   `sqld` in its tests.
2. **Checks on `purs-backend-es` output**, with `purs-prove --backend-es`. CI uses that, as it is what we
   ship.

What our SQL has to keep to, so that the model stays true:

- Every batch has a mode.
- Statements run in order and see what earlier ones did, so an order's status changes after
  everything that depends on the old one. Otherwise a rejected order never gives its stock back.
- The first statement that fails names the error. A purchase inserts its order first, so a retry
  after a lost answer fails there. SQLite then names the rule about one unpaid order per browser and
  not `orders.id`, so we read that order: if its id is ours, the first try went through. If the order
  already left the unpaid state before the retry arrived, SQLite names `orders.id` instead, so the
  retry handles both.
- Columns are `NOT NULL` where a `CHECK` uses them, as `NULL` passes a `CHECK`.
- A subquery in `SET` doesn't read the table that is being updated. The model wouldn't show what goes
  wrong there.
- The model lists unique constraints in the order of `CREATE TABLE`, with an `INTEGER PRIMARY KEY` last.

## Work in the other repositories

Morevi needs these, but they belong elsewhere. Nothing here blocks phases 1 and 2.

| Where | What | Until then | Needed by |
|---|---|---|---|
| `purescript-react-tanstack-start` | Done on `main` (`8f5e7c0`): `TanStack.Router.Locale`, `buildCommand` + `PURS_START_SKIP_BUILD`, `purs-start sync`/`check`, `PublicServerM` / RPC-scoped `createPublicGetFn`, phase-typed `NextResult`, `purs-backend-es` hoisted server-export pruning, numeric `SearchCodec` coercion, pure HTTP cookies, `runTestApiRoute` / delegated RPC testing, single-file route auto-splitting, `framework` vendor chunk, client `output-es` tree-shaking, stripped SSR-only hooks, and dropped-event-effect lint | — | Done |
| | A test of a build for Vercel | Our skeleton + E2E tests show it | Optional |
| Compiler fork | Done on `lazy-imports` (`5df804d2`): `Uint8Array`/`Buffer`, `Control.Promise.Promise`, adapter-tagged `Data.Either.Either` unions, `Data.Maybe.Maybe` nullish/optional outputs (with `Maybe` + `Nullable` inputs), implicit boundary resolution, `node:*` (`node:crypto`), `purs graph --npm-worker`, qualified `import npm` property-chain reads, and monorepo `@types/node` resolution | Zero handwritten JS FFI and no `packages/npm` wrapper in `morevi` | Done |
| | Releases with builds for Linux and Mac | CI builds and caches it, new Macs need Stack | Soon, optional |
| `purescript-prove` | Updated to `0cf6b25` (`JSInt`/array-bounds soundness, `JSInt` arithmetic/uncons Lean tactics, bounded `Int`/`Char` Lean splitting, `RETURNING *`, termination hygiene, `Array.unsnoc` models, guarded `Maybe` simp rules, safe `ps_plain`, DPOR/CLI performance & contract fixes) | — | Done |
| `react-basic-dom` fork | Nothing found, but so far we only built with it | | |
| `purs-backend-es`, not ours | Copy the JavaScript that the fork generates | `scripts/build` copies it | Optional |
| `purs-tidy`, not ours | Read npm imports | Those files aren't formatted | Optional |

## Phases

| | | Done when |
|---|---|---|
| 0 | Workspace, Linux build of the compiler fork, CI, Turso binding | CI builds with the fork and `purs-backend-es`, proves, and tests the binding against `sqld` |
| 0b | A skeleton on Vercel and Turso Cloud, next to phases 1 and 2: a page, a `GET` server function, a webhook, a job | It shows that CDN tags, `waitUntil`, jobs, foreign keys, FTS5 and image resizing (if run on Vercel) work there, what an open tab does after a deploy, and how far Dublin is from Georgia |
| 1 | `core`, with theorems | The theorems above are proved |
| 2 | `shop`, with checks | The checks and the state machine above pass |
| 3 | SQL, bank and email, on Vercel with only API routes | A sandbox purchase works, also when the function is stopped in the middle |
| 4 | Discogs import | A folder comes in as drafts to review, and importing again changes nothing |
| 5 | WordPress import | Products with photos, customers and orders are in, and old addresses redirect |
| 6 | Frontend and admin pages | The whole flow works in a browser in both languages, within limits we set for JavaScript and load time |
| 7 | Switch over | WordPress read-only, then the final import, then DNS moved. A restored backup was tried before |

An import saves where it got to and goes on in the next run, as a function may run for 5 minutes by
default and Discogs allows 60 requests a minute. Only one run at a time holds the import.

Old orders go into a table of their own that only the profile and admin pages read. They have statuses and
products that we don't, and must not reach the bank's job or the stock.

Photos need a place, as WordPress holds them now. I'd take Vercel Blob in Dublin, with sizes made
once when a photo comes in. Hobby caps Blob at 1 GB and 2,000 uploads a month (with a 30-day
lockout if exceeded), so phase 5's import needs Pro first—or Cloudflare R2 instead.

Phase 4 imports from the `MoreviTBS` Discogs collection using the existing note rules:
`field_id = 1` is the Goldmine media condition (defaulting to `Mint (M)`), `field_id = 2` is the
optional sleeve condition, and `field_id = 3` carries `<price> [x<qty>]` in GEL where an integer
price applies the `-0.01` rule (`"80"` → `79.99` GEL / `7999` tetri; `"80 x2"` → stock `2`). Items
with a missing or unparseable price note come in as `draft` with `0.00` GEL and cannot be published
until an admin sets a positive price. Imports deduplicate by `discogs_instance_id` (with
`discogs_release_id` indexed) so re-importing a folder changes nothing while separate physical
copies in different conditions or later shipments can still come in cleanly as drafts. Tracklists
keep matched YouTube preview links from Discogs `videos`, and genres/styles map into `categories`.

## Needed from you

For 0b:

- A Vercel project, where the free plan is enough, and a Turso database for testing in Ireland.

Before phase 5 (if using Vercel Blob for the WordPress photo import) and before phase 7: Vercel Pro.

For phase 3:

- Sandbox credentials from Bank of Georgia, which their authentication page links to.
- An email provider, and access to morevi.ge's DNS to send from it.

## Assumed until you say otherwise

- Records are also sold in the shop where they are picked up, so admin pages get a "sold in the shop"
  button.
- Orders are paid online, not at pickup.
- Prices are in GEL.
- Discogs is where products come from. After import, the shop's database decides price and stock.

## Open

- **Photos.** For now, Phase 4 keeps Discogs cover and gallery image URLs (matching the previous
  importer so admin draft review can select a cover image) until we decide on our own photography
  and image hosting. Phase 5's WordPress photos move to Vercel Blob or R2.
- **Audio previews.** Tracklists keep YouTube preview links matched from Discogs `videos` (and
  existing WooCommerce tracklist links in Phase 5).

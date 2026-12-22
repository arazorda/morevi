# Morevi

A record shop in PureScript. What we build and why is in [PLAN.md](PLAN.md).

You need Node 26, pnpm, [elan](https://lean-lang.org/install) and, for the compiler,
[Stack](https://docs.haskellstack.org).

```sh
pnpm run setup  # gets what versions.env says. The first time it builds the compiler, which takes a while
pnpm build
pnpm prove      # theorems and checks
pnpm test       # in a database of its own
pnpm format
```

To test against another database, set `TURSO_DATABASE_URL` and `TURSO_AUTH_TOKEN`. The tests drop and
create tables called `test_*` there.

For editors, put `scripts/bin` on the `PATH` first, so that they use our compiler.

| | |
|---|---|
| [core](packages/core) | The rules of the shop, without any effects |
| [turso](packages/turso) | Batches of SQL for Turso |
| [npm](packages/npm) | What `import npm` needs |
| [proofs](packages/proofs) | Theorems and checks |

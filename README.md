# Mycroft

A thin SMT solver wrapper for PureScript, in the style of Haskell's
[`simple-smt`](https://hackage.haskell.org/package/simple-smt): a
solver subprocess kept in lockstep, s-expressions in, s-expressions
out, and a small typed veneer over SMTLib2. Explicitly *not* an SBV
port — no symbolic-value EDSL, no overloading tricks; smart
constructors and one process, small enough to hold in your head.

Named for the smarter, sedentary brother: he does no legwork — you
bring him the facts and he pronounces.

## This package

**`mycroft`** — the wrapper proper. Three layers:

- `Mycroft.SExpr` — atoms and lists, a printer, and a streaming
  parser for chunked solver stdout. Pure, golden-tested, no solver
  needed.
- `Mycroft.Solver` — the session. Spawns the solver (`z3 -in -smt2`
  by default), sets `:print-success` immediately so every command
  yields exactly one response, and framing is trivial: write one
  form, read one form. The `Transport` / `newSolverWith` seam lets an
  alternate wire (see `mycroft-z3-wasm`) reuse the whole session.
- `Mycroft.SmtLib` — the veneer: `declareEnum`, `declareConst`,
  `declareFun`, `assert`/`assertNamed`, `checkSat`, `getModel`,
  `getUnsatCore`, `push`/`pop`/`inNewScope`, term builders, and a
  sum-of-ite cardinality helper (`countEq`). Since 1.1:
  - **optimisation** — `minimize`/`maximize` (several are
    lexicographic, first added first; `setObjectivePriority` for Pareto
    or box), `assertSoft` with a weight and a group, and
    `getObjectives` to read each objective's value back;
  - **assumptions** — `checkSatAssuming` and `getUnsatAssumptions`
    (after `produceUnsatAssumptions`): ask "sat if these held?" without
    asserting anything, and be told which of them were to blame;
  - **reading values** — `getValue` on any terms, and `readInt` /
    `lookupInt`, which read negative Ints (`(- 7)`) as well;
  - **comparison and arithmetic** — `leT`, `ltT`, `geT`, `gtT`, `subT`,
    `negT`, `mulT`, `divT`, `modT`;
  - **scripts as values** — every command is a `Command` before it is
    sent, so `printScript` writes a whole script (for `z3 file.smt2`)
    without a solver, and `runScript` sends the same values in
    lockstep. `runCommand` is the escape hatch for a response Mycroft
    does not decode;
  - **limits** — `setTimeLimit`, `getReasonUnknown`, `getStatistics`,
    and `getInfo` for the rest.

  The empty connectives are their identities: `andT []` is `true`,
  `orT []` is `false`, `addT []` is `0`, `mulT []` is `1` and
  `distinct []` is `true` (1.0 sent `(and)`, which z3 rejects).

Everything above `Mycroft.Solver` is built on its one primitive,
`command`, so a backend written against the `Transport` seam gets the
new commands with no change.

## Companion packages (their own repos, published separately)

- **[`mycroft-z3-wasm`](https://github.com/afcondon/purescript-mycroft-z3-wasm)**
  — the WASM backend: the official `z3-solver` npm package (Z3 compiled
  to WebAssembly) behind the same `Solver` interface, via `newSolverWith`
  and a persistent `Z3_eval_smtlib2_string` context. No native binary;
  Node today, browser (cross-origin-isolated) tomorrow.
- **[`baskerville-mycroft`](https://github.com/afcondon/purescript-baskerville-mycroft)**
  — the bridge to [Baskerville](https://github.com/afcondon/purescript-baskerville)'s
  oracle seam, `Baskerville.Conformance.Smt`. The solver replaces world
  *enumeration* while claim *iteration* survives; the instruments mirror
  `Baskerville.Conformance` one for one — `entailed`, `countermodel`,
  `unsound`, `gap`, `explainOr` — plus `whyEntailed`, the unsat core over
  the named observations.

## Quick taste

```purescript
main = launchAff_ do
  s <- newSolver z3Config
  x <- declareConst s "x" tInt
  assert s (app ">" [ x, intLit 5 ])
  r <- checkSat s          -- Sat
  m <- getModel s          -- x ↦ 6
  stop s
```

### Optimisation

Two Ints in [0, 10] summing to at least 12; make `x` as small as
possible, then, among those answers, `y`:

```purescript
main = launchAff_ do
  s <- newSolver z3Config
  x <- declareConst s "x" tInt
  y <- declareConst s "y" tInt
  assert s (andT [ leT (intLit 0) x, leT x (intLit 10), leT (intLit 0) y, leT y (intLit 10) ])
  assert s (geT (addT [ x, y ]) (intLit 12))
  minimize s x             -- first objective: ranked first
  minimize s y
  r <- checkSat s          -- Sat
  objectives <- getObjectives s
  -- map (readInt <<< _.value) objectives == [ Just 2, Just 10 ]
  stop s
```

### Assumptions

Ask about literals without asserting them, and get back the ones to
blame:

```purescript
main = launchAff_ do
  s <- newSolver z3Config
  produceUnsatAssumptions s
  p <- declareConst s "p" tBool
  q <- declareConst s "q" tBool
  r <- declareConst s "r" tBool
  assert s (notT (andT [ p, q ]))
  r1 <- checkSatAssuming s [ p, q, r ] -- Unsat
  blamed <- getUnsatAssumptions s       -- [ p, q ]: r is not to blame
  r2 <- checkSatAssuming s [ p, r ]     -- Sat: nothing was asserted, nothing to pop
  stop s
```

## Tests

```bash
spago test                         # golden + property + z3 integration + optimisation
```

Needs `z3` on `PATH`. The companion repos carry their own suites:
`baskerville-mycroft` proves the agreement law (on fixtures small
enough to enumerate — the Sudoku chain puzzle — the SMT oracle and
Baskerville's counting oracle agree on `entailed` and `gap` claim for
claim, all 1458 of them), and `mycroft-z3-wasm` replays the same
integration beats with no `z3` binary at all.

## Design

The full design record — layer stack, the Cluedo demo plan, phases,
non-goals — lives in the Baskerville repo at
[`docs/smt-oracle-design.md`](../purescript-baskerville/docs/smt-oracle-design.md).

# Fast Cambria: compiler specification

Status: agreed plan, first written 14 December 2026, revised the same day after the interpreter refactor landed. Owner: Jack Liell-Cock. Repo: `jacklc3/cambria`. All work is on the branch `compiler`, cut from `main` at commit `f0a9a08`.

## Goal

Make Cambria a fast language for multi-shot effect handlers with local state, by adding a compiler alongside the interpreter. The interpreter stays as the reference semantics.

Target: performance comparable to Koka and Effekt on handler-heavy programs, and better than them where multi-shot continuations meet local state.

## Out of scope

- Changes to the type system or to the meaning of existing programs.
- Garbage collection of weak stores beyond what is listed under Deferred.
- A custom native runtime (see Deferred).

## Background an agent must know

**"Parametrized" has a specific meaning here.** `with [$loc -> Name] handler {…}` instantiates an abstract parameter *type*. Operations consume and bind values of that type. It does not mean a handler that carries a state parameter. Parameter types are erased at run time: `eval` ignores the signature on `CHandle`.

**Handlers are ordinary deep, dynamic handlers.** Lookup is by operation name through the enclosing handlers. Keep it dynamic; do not switch to lexical handlers.

**State is handler-threaded data.** There is no native mutable state. A state handler returns a function of the store:

```
get a k -> return (fun s -> k (wlookup (a, s)) s)
finally st -> st wempty
```

So `get` and `set` are not tail-resumptive in this form: `k` is called later, under a lambda.

**Continuations are multi-shot.** A clause may call `k` any number of times (`examples/jumps_sum.cba`, `examples/partialdiff.cba`). Each resumption must see the state as it was at capture.

**Syntactic and runtime values are different types.** `Syntax.Core.Value` is the syntactic category of the calculus. `Interpreter.Value.Value` is what evaluation produces. Both wrap `Ground` (`Syntax/Ground.hs`) for literals, unit, pairs and sums. Lists, maps, weak maps, names, closures, continuations and primitives are runtime only. Do not call the syntactic one a "term".

**The interpreter is an abstract machine over frames.** `Interpreter/Value.hs` defines

```haskell
data Frame = FDo Ident Computation Env | FHandle Handler Env
type Cont  = [Frame]                    -- innermost first
```

and `Interpreter/Semantics.hs` defines `eval :: Env -> Cont -> Computation -> Result` and `resume :: Cont -> Value -> Result`, with `Result = Pure Value | Impure Op Value Cont`.

- An operation walks the frames to the nearest `FHandle` with a clause for it. The frames up to and including that handler become the captured continuation, bound to `k` as `VCont`.
- Applying a `VCont` prepends its frames to the current continuation.
- A value returning into an `FHandle` runs the return clause in the handler's environment.
- `finally` is an `FHandle` without the clause, followed by an `FDo` that runs the clause in the handler's environment.
- An operation no frame handles yields `Impure op v k` with the whole continuation. `Interpreter/Runtime.hs` resumes it from the top-level operation table.

This machine is the specification for the CPS translation: `resume` is applying the return continuation, and the frame walk is the handler lookup.

**Why the interpreter is still slow.** Each operation walks every frame up to its handler, including `FDo` frames. Resuming appends lists. Environments are string-keyed maps. Stores written as closure chains (`examples/local_state_fun.cba`) or as `VMap` association lists are O(n) per access.

## Decisions already made

Do not reopen these without asking Jack.

1. The compiler is written in Haskell and reuses the front end unchanged, through `Elaborate.elaborate`.
2. The first backend is Chez Scheme.
3. Compilation is by CPS translation. Multi-shot continuations are closures; no stack copying in the first version.
4. `Interpreter/Semantics.hs` is the reference. If compiled output differs from the interpreter, the compiler is wrong.
5. Stateful handlers are added as surface sugar that desugars to the current function-carrier form.
6. `finally` stays for now, with the meaning the interpreter gives it.
7. Garbage collection and a custom runtime are deferred.
8. The interpreter and the compiler are sibling back ends. Neither imports the other.

## Repo map

| Path | Role | Changes? |
|---|---|---|
| `src/Syntax/Types.hs` | Types, effect rows, schemes | Only in M4 |
| `src/Syntax/Ground.hs` | Shared ground constructors | No |
| `src/Syntax/Core.hs` | Core AST: syntactic values, computations, handlers | Only in M4, for an annotation parameter |
| `src/Syntax/Sugared.hs` | Surface AST | Only for stateful-handler sugar (M3a) |
| `src/Parsing/` | Token, lexer, parser, desugarer | Only for stateful-handler sugar (M3a) |
| `src/Inference/` | Type and effect inference | Only in M4, and all type tests must still pass |
| `src/Primitives.hs` | Primitive names and type schemes, aliases, built-in operation arities, `initialCtx` | Extend in M2 only |
| `src/Elaborate.hs` | `elaborate`: parse, desugar, infer | Only in M4 |
| `src/Interpreter/Value.hs` | Runtime values, environments, frames, continuations | Reference |
| `src/Interpreter/Semantics.hs` | Reference evaluator: `eval`, `resume` | No |
| `src/Interpreter/GC.hs` | `collect :: Cont -> Cont`, mark and sweep over frames | No |
| `src/Interpreter/Primitives.hs` | Haskell implementations, `initialEnv` | Extend in M2 only |
| `src/Interpreter/Runtime.hs` | Top-level operations (`fresh`, `gc`, `print`, `read`, `flip`, `bernoulli`, `uniform`) and `interpret` | Reference for the Chez prelude |
| `src/Compiler/` | New: IR, CPS translation, Chez code generation, `compile` | All compiler code goes here |
| `runtime/chez/` | New: the Scheme prelude | |
| `test/Main.hs`, `test/cases/` | 113 cases with `@expect-type`, `@expect-value`, `@expect-error` directives, plus a check that primitive schemes and implementations have the same keys | Extend |
| `examples/` | 21 programs the test suite also forces to run | Reference workloads |
| `.github/workflows/ci.yml` | Builds and tests on four GHC versions | Extend in M0 |
| `web/` | Wasm playground built from the interpreter | Leave working |

Build with `cabal build all`, test with `cabal test`. The test harness evaluates with `eval initialEnv [] ast`. New modules are added to the `interpreter` common stanza in `cambria.cabal`, or to a new stanza for the compiler.

**Names.** `elaborate` stops after inference. `interpret` is elaborate then evaluate. `compile` is elaborate then generate code, and is the compiler's entry point.

**Dependency rule.** `Syntax`, `Parsing`, `Inference`, `Primitives` and `Elaborate` import nothing under `Interpreter` or `Compiler`. `Compiler` imports nothing under `Interpreter`.

## Milestones

All milestones are done on the `compiler` branch, with no pull requests. Each lists what must be true before it is done.

Intermediate commits are fine. The completion of a milestone is marked by a single commit, made only once its done condition holds, whose subject is `M<n> complete: <milestone title>` (for example `M1 complete: CPS compiler to Chez, no optimization`) and whose body contains the differential-test summary. No other commit uses that subject form.

### M0. Harness

- Add a second executable (or a `--backend=chez` flag) that compiles a `.cba` file to Scheme and runs it.
- Add a differential test mode: every file in `test/cases/` and `examples/` runs through both the interpreter and the compiler, and the printed results must be identical strings.
- The compiled program must render values exactly as `Show` does for `Interpreter.Value.Value` and `Result` (`Pure: …`, `Impure: !op …`, `<closure>`, `<primitive>`). Continuations print as `<closure>`.
- Random operations (`flip`, `bernoulli`, `uniform`) must draw from a shared recorded sequence in differential mode, so both sides agree.
- Add Chez to `.claude/hooks/session-start.sh` and to the CI workflow.
- Record interpreter timings for the examples as the baseline, noting the commit they were measured at.

Done when: the harness runs and reports every case as "not yet compiled" without crashing.

### M1. CPS compiler to Chez, no optimization

- An untyped core IR produced from the `Computation` that `elaborate` returns.
- CPS translation for deep handlers with multi-shot continuations, following the frame machine in `Interpreter/Semantics.hs`. Reference: Hillerström, Lindley, Atkey and Sivaramakrishnan, "Continuation Passing Style for Effect Handlers" (FSCD 2017).
- Unhandled operations forward to the enclosing handler, then to the top-level operation table, and otherwise produce `Impure: !op v`.
- A Scheme prelude implementing every key of `Primitives.primitives` and its aliases, and the top-level operations in `Interpreter/Runtime.hs`.
- A test that the prelude defines exactly the keys of `Primitives.primitives`, matching the existing check for the interpreter.
- Pure code may be CPS-translated too at this stage.

Skipped in compiled mode until garbage collection is addressed: programs that call `!gc` (`examples/local_state_gc.cba`, `examples/collect.cba`, and the weak-store cases under `test/cases/parameter/`). List every skipped file explicitly in the harness. Do not skip anything else.

Done when: all other cases and examples produce identical output in differential mode.

### M2. Fast store primitives

- Replace the association-list map behaviour and the weak-map operations in the Chez prelude with a persistent map (HAMT or equivalent).
- Printed output must stay identical to the interpreter. `Show` for `VMap` prints entries in insertion order, so either preserve that order or agree a canonical order with Jack and change both sides together.

Done when: differential tests pass and a store-heavy benchmark shows access cost independent of store size.

### M3a. Stateful handlers as sugar

Blocked on Jack: the surface syntax and the name. Do not call them "parametrized handlers".

- Clauses take and pass the handler's state explicitly, along the lines of `get a k s -> k (wlookup (a, s)) s`, with an initial state and a `return` clause that receives the final state.
- Implement in `Syntax/Sugared.hs`, the parser and `Parsing/Desugar.hs` as a desugaring to the existing function-carrier form. The core syntax, inference and the interpreter do not change.
- Add tests, and rewrite one local-state example in the new form with an identical result.

This milestone does not depend on M1 and can run in parallel.

### M4. Evidence passing and in-place clauses

- Add an annotation parameter to the core syntax, and have `elaborate` return the tree annotated with types and effect rows. The interpreter ignores the annotations.
- Keep code with an empty effect row in direct style.
- Classify each operation clause by its use of `k`: tail-resumptive, used once, used many times, or escaping.
- Pass handlers as evidence so an operation is a direct call, with no search.
- Run tail-resumptive clauses in place. The clause must see only the handlers outside its own, and a capture inside the clause must include the suspended clause.

References: Xie and Leijen, "Generalized Evidence Passing for Effect Handlers" (ICFP 2021); Xie et al., "Effect Handlers, Evidently" (ICFP 2020).

Done when: differential tests pass and operation cost no longer grows with handler depth.

### M3b. Native stateful handlers

Depends on M3a and M4.

- Compile stateful handlers without the function carrier: the state lives in a slot belonging to the handler, and `get`/`set`-shaped clauses run in place.
- Each resumption has its own state. Snapshot the state pointer when a continuation is captured and reinstate it on resume. A shared mutable box is a silent bug.

Done when: a test resumes a continuation twice under a stateful handler and each branch sees its own state, matching the interpreter.

### M5. Optimizer

- Inline clauses of statically known handlers.
- Specialize effect-polymorphic functions on their handlers.
- General simplification.

Open-ended. Every change needs a benchmark showing it helps.

### M6. Benchmarks

- Port the community effect-handlers benchmark suite.
- Add multi-shot and local-state workloads based on the examples.
- Report against the interpreter baseline, and against Koka, Effekt and OCaml 5 where they can be installed.

## Rules for agents

- Do not change anything under `src/Interpreter/` except to add a primitive in M2.
- Do not change the typing of existing primitives.
- Do not change the meaning of any existing program. A test that changes result is a bug in the new code.
- Do not edit a test's expectations, and do not skip or delete a failing test. Report it.
- Keep to the dependency rule above, and check it with grep before a milestone's completion commit.
- Ask Jack before deciding anything marked as blocked, or any language-design question not covered here.
- Keep the playground build in `web/` working.
- Work only on the `compiler` branch. Do not open pull requests or push to `main`.
- End each milestone with its completion commit, as described under Milestones, with the differential-test output in the commit body.

## Deferred

- **Weak stores and `!gc` in compiled code.** Needs host ephemerons, and a check that they mean the same as `Interpreter.GC.collect`.
- **A custom native runtime** in C or Rust (stack switching, relocatable frames, its own collector). Only if M6 shows Chez's continuations or memory management are the bottleneck.
- **A Wasm backend** for a compiled playground.
- **Removing `finally`.** A language decision for Jack.
- **Soundness proofs** of the stateful-handler desugaring and the in-place rewrite. Jack's own work.
- **Concurrent garbage collection.**

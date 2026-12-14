# Interpreter refactor: separate runtime values, frame-based continuations
 
Status: agreed plan, 14 December 2026. Owner: Jack Liell-Cock. Repo: `jacklc3/cambria` (branch `main`, commit `54c3b5d` when written).
 
This work comes before the compiler work in `fast-cambria-spec.md`.
 
## Goal
 
1. Give syntactic values and runtime values different types, so that using one where the other is expected is a type error.
2. Represent continuations as a list of frames instead of synthesized syntax.
 
No program changes meaning. No test changes its expected output.
 
## Why
 
`Syntax.Value` currently holds both what the desugarer produces (`VVar`, `VFun`, `VRec`, `VHandler`, `VAnnot`) and what the evaluator produces (`VFunClosure`, `VRecClosure`, `VHandlerClosure`, `VPrimitive`, `VName`, `VMap`, `VWeak`, `VList`). Forgetting to turn a function into a closure type-checks and fails at run time.
 
The types are merged because `Semantics.hs` builds continuations by embedding runtime values back into syntax:
 
- `newCont` builds `CDo x (CApp f (VVar y)) c2`, where `f` is a closure.
- `deepHandle` builds `CHandle (VHandlerClosure h henv) [] c'`.
- `Runtime.hs` builds `CApp k (VName …)` and `CApp (collect k) VUnit`.
- `VPrimitive` holds `Value -> Computation`.
 
This rebuilding at every `CDo` is also why the interpreter is slow.
 
## Terminology
 
Both types are values. `Syntax.Value` is the syntactic category of the calculus, before evaluation. The new type is the runtime value. Do not call the syntactic one a "term".
 
`Ground` names the constructors of ground types: base types, products and sums. The components of a `Ground` need not themselves be ground, so a pair of closures is a `GPair`.
 
## Design
 
### Shared ground constructors
 
The constructors common to both are literals, unit, pairs and sums. Lists, maps, weak maps and names never appear in desugared syntax, so they are runtime only.
 
```haskell
data Ground r
  = GInt Integer | GDouble Double | GBool Bool | GString String | GUnit
  | GPair r r
  | GEither Side r
  deriving (Functor, Foldable, Traversable)
```
 
### Syntactic values (`Syntax.hs`)
 
```haskell
data Value
  = VGround (Ground Value)
  | VVar Ident
  | VFun Ident Computation
  | VRec Ident Ident Computation
  | VHandler Handler
  | VAnnot Value ValueType
```
 
`Computation` and `Handler` keep their current constructors and contain only syntactic values.
 
### Runtime values (new module, default name `Runtime.Value`, imported qualified)
 
```haskell
data Value
  = VGround (Ground Value)
  | VClosure Ident Computation Env
  | VRecClosure Ident Ident Computation Env
  | VHandlerClosure Handler Env
  | VCont Cont
  | VPrim (Value -> Value)
  | VName Name
  | VMap [(Value, Value)]
  | VWeak (Map.Map Name Value)
  | VList [Value]
 
newtype Env = Env (Map.Map Ident Value)
```
 
`Env` moves here, since it maps identifiers to runtime values.
 
### Continuations (step 2)
 
```haskell
data Frame
  = FDo Ident Computation Env       -- rest of a do-binding
  | FHandle Handler Env             -- an installed deep handler
 
type Cont = [Frame]                 -- innermost frame first
 
data Result = Pure Value | Impure Op Value Cont
```
 
- Performing an operation searches the frames for the nearest `FHandle` with a clause for it. The frames up to and including that handler become the captured continuation, bound to `k` as `VCont`. The clause runs with the remaining frames.
- Applying a `VCont` pushes its frames onto the current continuation and returns the argument into them. It can be applied any number of times.
- A value returning into an `FHandle` runs the handler's return clause in the handler's environment.
- An operation no frame handles yields `Impure op v cont` with the whole continuation, as now.
- `finally` keeps its current meaning: a `do`-binding around the handle expression, with the clause run in the handler's environment.
 
## Constraints
 
- **Public interface.** `eval :: Env -> Computation -> Result` and `compile` keep their signatures, since `test/Main.hs` calls them. `Show Result` output is unchanged.
- **Printing.** Runtime values print exactly as today. `VCont` prints as `<closure>`, as continuations do now. Closures, continuations and primitives remain unequal to everything under `Eq`.
- **Primitives.** `VPrim` holds `Value -> Value`. Every current primitive is of the form `CReturn $! f v`, so nothing is lost. Keep the strictness.
- **Initial environment.** `initialEnv` becomes an environment of runtime values. `[]`, `empty` and `wempty` are runtime values there.
- **Inference.** `Infer.hs` has cases for `VName`, `VPrimitive` and `VFunClosure`. They become unreachable and are deleted. Nothing else in `Inference/` changes.
- **Collector precision.** `GC.collect` computes liveness through the free variables of the code in each closure, not through whole environments. A name bound in an environment but never referenced is dead. Keep exactly that rule when moving to frames, since the weak-store tests depend on it. Keep the `share` behaviour that returns the original value when nothing was swept.
- **Top-level operations.** `OpTable` changes type, because handlers no longer return a synthesized `Computation`. `web/wasm/Main.hs` defines its own table and must be updated in the same change.
- **Extensions.** `DeriveFunctor`, `DeriveFoldable` and `DeriveTraversable` only. No GADTs, DataKinds or type families.
- **Build.** New modules are added to the `interpreter` common stanza in `cambria.cabal`. The playground build in `web/` must still work.
 
## Steps
 
Two pull requests, in this order, so that a failure can be attributed.
 
### Step 1. Split the value types
 
- Introduce `Ground`, the runtime value module and the trimmed `Syntax.Value`.
- `evalValue` becomes a function from syntactic to runtime values. Its structural cases use `fmap` over `Ground`.
- Keep the current bubbling evaluator. Where it embedded a runtime value in syntax, bind that value in the environment under a fresh identifier (leading underscore, unbindable in the surface) and refer to it with `VVar`.
- Update `Primitives.hs`, `Runtime.hs`, `GC.hs`, `Infer.hs`, the parser and desugarer for the new constructors.
 
Done when: `cabal test` passes with no change to any expectation, and the playground builds.
 
### Step 2. Frame-based continuations
 
- Replace the bubbling evaluator with a machine over `Cont`, as described above. It must run in constant Haskell stack for tail calls.
- Add `VCont` and remove the fresh-identifier workaround from step 1.
- Rewrite `GC.collect` to take and return a `Cont`, marking and sweeping frames, their environments and their code.
- Update `Runtime.hs` and `web/wasm/Main.hs` to resume a `Cont` with a value.
 
Done when: `cabal test` passes with no change to any expectation, the playground builds, and timings for the programs in `examples/` are recorded before and after.
 
## Rules for agents
 
- Do not change the meaning of any existing program. A test that changes result is a bug in the new code.
- Do not edit a test's expectations, and do not skip or delete a failing test. Report it.
- Do not change the type system, the surface syntax or the desugaring.
- Ask Jack before choosing module or constructor names other than the defaults here.
- Keep the two steps in separate pull requests.

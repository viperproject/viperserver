# The verification debugger

The verification debugger lets a user interrogate a failed Viper verification: it shows the symbolic state,
the path conditions and the assumptions at the point where verification failed, and lets the user modify them
and re-run the prover. It only works with the Silicon backend and it is **experimental**.

This document describes how the feature is put together across the three repositories, so that it can be
extended without having to re-discover the architecture.

## Overview

```
viper-ide (TypeScript)                   ViperServer (Scala)                     Silicon (Scala)
─────────────────────                    ───────────────────                     ───────────────
ViperDebugAdapterDescriptorFactory ─LSP─▶ Receiver.onStartDebugAdapter
                                           DebugAdapterServer (opens a socket)
VS Code's debugger UI  ◀──────── DAP ───▶ ViperDebugAdapter
DebugCommands (menus) ── custom DAP ──▶     DebugSessionRegistry.start
DebugCodeActionProvider                       ViperServerService.startDebugVerification
                                                (re-verifies with --enableDebugging)
                                            ServerDebugSession            ───────▶ SiliconDebugSession
                                            DapModel                      ◀─────── ObligationModel
```

The debugger is a regular VS Code debug session of type `viper`. Its debug adapter runs inside ViperServer and
speaks the [Debug Adapter Protocol](https://microsoft.github.io/debug-adapter-protocol/) (DAP) on a socket of its
own; the only LSP message involved is the one that opens that socket.

`SiliconDebuggerCli` is the second client of the same API and provides Silicon's `--enableDebugging` REPL. It offers
assumptions, proving, counterexamples, folding and unfolding (with their cases), instantiating foralls and obtaining
witnesses of exists, but no breakpoints or stepping: it only opens the obligations of failures.

## Silicon

Debugging is enabled with `--enableDebugging`, which makes Silicon record a `DebugExp` for every assumption
and keep the expression form of the store, the heap and the path conditions. When a verification fails, a
`SiliconDebuggingFailureContext` (see `interfaces/Verification.scala`) is attached to the failure; it holds the
live `State` and `Verifier` of the failing branch.

At the end of `DefaultMainVerifier.verify`, a `SiliconDebugSession` is created from those failure contexts and
published via `Silicon.debugSession`. It is *not* started interactively there — the CLI picks it up in
`SiliconRunnerInstance.runMain`, and ViperServer picks it up from the `Silicon` instance.

| File | Purpose |
|---|---|
| `debugger/SiliconDebugSession.scala` | The headless API: open an obligation, add/remove assumptions, prove, change prover/timeout/print configuration. Not thread-safe. |
| `debugger/ProofObligation.scala` | All state of one obligation being debugged. |
| `debugger/DebugModel.scala` | The serializable model of an obligation (`ObligationModel`, `DebugNode`, `CounterexampleModel`, ...). |
| `debugger/CounterexampleModelBuilder.scala` | Turns a mapped counterexample into the same node model. |
| `debugger/ObligationModelBuilder.scala` | Builds that model from a `ProofObligation`. |
| `debugger/DebugRenderer.scala` | Renders the model as the text the CLI prints. |
| `debugger/SiliconDebuggerCli.scala` | The REPL, a thin client of the API. |
| `debugger/DebugExp.scala` | The recorded assumptions, and their conversion to model nodes. |
| `debugger/DebugParser.scala`, `debugger/DebugTypechecker.scala` | Parsing/typechecking of expressions the user enters, including versioned identifiers (`x@3`) and `old[debug@label](e)`. |

Adding a new debugger operation means adding a method to `SiliconDebugSession` that returns a
`DebugCommandResult`, and then exposing it in both clients.

## ViperServer

A debug session is started **on demand** for a single verification error: normal verifications are not slowed
down by the debug instrumentation. `ViperServerService.startDebugVerification` builds the AST, then re-verifies
with `--enableDebugging --disableCaching` (and `--select <member>`, falling back to the whole file if that does
not reproduce the error), keeping the verifier alive afterwards.

Keeping the verifier alive is what `ViperBackend`'s and `VerificationWorker`'s `keepVerifierAlive` flag is for:
normally `ViperBackend.execute` stops the verifier in a `finally`. The `onFinished` callback of
`VerificationWorker` hands the resulting `Silicon` instance to `ViperCoreServer.verifyForDebugging`.

`ServerDebugSession` owns the Silicon instance and serializes all commands onto one chain of futures running on
the `VerificationExecutionContext` — a session owns a prover process and mutable symbolic state, and the LSP
handler threads must not block on prover round-trips.

`DebugSessionRegistry` (one per `ClientCoordinator`, but with a server-wide single-session rule) starts, finds
and closes sessions. A session is closed when the debugged file is edited or closed, when a new session is
started, when the client disconnects, and on shutdown. While a session is open, verifications are refused
(`Receiver.onVerify` answers with `VerificationNotStarted`); the user has to stop the debugger first. Whoever
shows a session registers with `ServerDebugSession.onClose` to learn that, and why, it was closed.

The message stream of a debug run goes to `DebugDrainActor` rather than the file's `RelayActor`: relaying it
normally would overwrite the user's diagnostics and emit spurious state-change notifications. Its progress
messages are shown in the Debug Console instead.

## Protocol

### Starting the debug adapter (LSP)

The `StartDebugAdapter` request (`frontends/lsp/CommandProtocol.scala`, payload in `frontends/lsp/DebugProtocol.scala`,
mirrored in viper-ide's `client/src/ViperProtocol.ts`) makes `DebugAdapterServer` open a socket and returns its
port. The socket accepts a single connection, within 30 seconds, and listens on all interfaces like the LSP
socket does, so that an IDE attached to a remote ViperServer can reach it. The IDE's
`ViperDebugAdapterDescriptorFactory` returns that port to VS Code, which then talks DAP to it directly.

### The debug adapter (DAP)

`frontends/lsp/debug/dap/ViperDebugAdapter.scala` implements LSP4J's `IDebugProtocolServer`:

| DAP | The verification debugger |
|---|---|
| `launch` | Takes `uri` (or `program`), `backend`, `customArgs`, `failure` (`line`, `column`, both 0-based, and `message`), `restrictToMember` and `counterexample`. The IDE's `ViperDebugConfigurationProvider` fills these in from its settings. |
| `configurationDone` | Starts the debug run via `DebugSessionRegistry.start`, with a `DebugRunController` (see "Breakpoints" below). If there are breakpoints, the whole file is verified, even if `restrictToMember` is set. |
| `setBreakpoints` | Line breakpoints, handed to the controller; on statements, or on preconditions, postconditions and loop invariants (see "Breakpoints" below). They are reported as unverified until the verification has started; then `breakpoint` events report where each one stops. A breakpoint may have a condition, a Viper expression: it stops unless the condition is provably false in the paused state, since a symbolic state stands for many concrete states, in some of which the condition may hold. A condition that cannot be checked (e.g. because it does not typecheck) stops, with a message in the Debug Console. |
| `setExceptionBreakpoints` | The filter `failures` ("Verification failures", off by default) makes the verification pause at every final verification failure, with the failure's proof obligation (including its assertion and counterexample). |
| threads | While the debug run is verified: thread 1, "Verification", stopped (reason `breakpoint`, `step`, `pause` or `exception`) whenever the verification is paused. Afterwards: one thread per verification error, thread `i + 2` for failure `i`, all stopped (reason `exception`) at their error, the one matching `failure` first. |
| `stackTrace` | One frame per thread, at the paused statement, the specification conjunct about to be checked, or the error; the frame id is the thread id. Before a specification is checked, the frame's name says which one, e.g. "client: before checking the precondition of \`inc\` (call on line 14)". |
| `scopes` | Assertion, Assumptions, Store, the heap(s), Branch conditions, the counterexample (if computed), axioms and declarations (if shown), and the prover settings. A verification paused before a statement has no assertion and no counterexample; one paused before a specification is checked has the specification's conjunct as its assertion, which `:prove` checks the way the verification is about to. Silicon's session has one current obligation, so opening a frame of another error's thread opens that thread's obligation and discards the changes made to the previous one. |
| `variables` | The `DebugNode`s of a scope, see `DapModel`. Assumptions are named `[id]`, the id the user refers to them by, and the chunks of the current heap `[hn]` (`DebugNode.handle`), by which `:remove h3` removes them; their menu context is `chunk`, or `predicate` for a predicate chunk; nodes of the form `name -> value` are split. Children beyond what the model contains are requested with `SiliconDebugSession.expand`. References are dropped whenever the obligation changes. What the user added with a debugger command (assumptions, instances and witnesses, heap chunks, store entries and branch conditions) is marked with a leading ✎, and its `type`, which VS Code shows on hover, names the command, e.g. `added by: unfold cell(x@1)`. The assumptions and chunks of the program that the user removed are listed in the scope "Removed in debugger", with `removed by: …` as their type and no menu context. Silicon records all this in `ProofObligation.userChanges` (`UserChanges`); its CLI marks the same entries with `(added by: …)`, prints the assumptions the user added in a section `Assumptions added by <command>:` per command and prints a section "Removed in the debugger". If Silicon's dependency analysis (`--dependencyAnalysis`) was enabled for the member an assumption is from, and the user did not change it, its `type` instead says where it came from, e.g. `from: x.f >= 0 (file.vpr @ line 15)` (`DebugExp.dependencySource`, set once in `Decider.addDebugExp`); the CLI shows the same text as `(from: …)`. Heap chunks get the same treatment: `Decider.chunkOrigins`, filled in by `DependencyAnalysisAwareDeciderProvider.registerChunk` (the one place every `DependencyAnalysisAwareChunkFactory` method goes through), records the source for each chunk it creates, keyed by the chunk itself since (unlike assumptions) a chunk has no id of its own; `SiliconDebuggingFailureContext`/`ProofObligation` carry a snapshot of it the same way they already did for `analysisLabels`, and `ObligationModelBuilder` looks a chunk up in it when building its `DebugNode`. As of 2026-11-24, this is turned on for every debug run: `ViperServerService.debugArgs` adds `--dependencyAnalysis computeGraphOnly --proverArgs "proof=true unsat-core=true"` via `dependencyAnalysisArgs`, unless the user's own arguments already pick an incompatible prover, assertion mode or custom `--proverArgs` (checked, never silently overridden). Three debugger+dependency-analysis crashes found and fixed while testing this: a chunk's permission is `Ite(label, ..., NoPerm)`, and replaying an obligation without also replaying that `label`'s truth made every such chunk look like it had no permission (`ProofObligation.analysisLabels`); and a called method's parameters are bound to fresh variables under the dependency analysis (`Executor.callArgumentBindings`), which crashed in debug mode at three points that had never needed to handle a missing expression/DebugExp before. Fixing those took the ViperServer debugger specs with it on from 2134s and 9 failures down to 1238s and 5. The stale 5th failure (an older test asserting no program item has a `type` before the user changes anything, which a `from: …` type now legitimately contradicts) was fixed in `DebugAdapterSpec`. The remaining 4 are a genuinely separate, unfixed, accepted bug: with `--proverArgs "proof=true unsat-core=true"` (which `--dependencyAnalysis` requires), Z3 can return a counterexample model with a quantified function interpretation, e.g. `(forall ((...)) ...)`, that Silver's model parser (`Model.apply`, `ModelParser`) does not support and throws on; reproduces without the debugger too, given `--select`, a member with the right quantifier shape, and `--counterexample=mapped`. Those 4 cases (quantifier instantiation/witness tests under `--counterexample=mapped`) time out rather than fail cleanly, until that upstream parser gap is fixed (it is not specific to multiple quantifiers in one member, as first thought: any `forall` can trigger it once counterexamples are on, which is why `DebugAdapterSpec`'s own test for the next feature uses a quantifier-free program instead). A successful `:prove` or a bare-expression check also marks which assumptions Z3 actually used: `Prover#enableUnsatCoreTracking`/`unsatCoreLabels` (generalized from `DependencyAnalysisAwareZ3ProverStdIO`'s own, DA-specific unsat-core bookkeeping onto `ProverStdIO` itself, gated by a per-prover flag rather than the global `--enableUnsatCores`, so a debug session's own throwaway prover can always track cores) pairs with `Decider.debuggerAssume` naming every term it replays after `DebugExp.unsatCoreLabel(id, index)`; `SiliconDebugSession.prove`/`assertExp` reset the core before checking and turn the labels back into ids (`SiliconDebugSession.idsFromUnsatCoreLabels`) on success, applied in `buildModel` as `DebugNode.usedInProof`, reusing the same display plumbing as `dependencySource`: `(used in proof)` in the CLI, a leading `✓ ` in the IDE. Z3 only tracks named assertions for an UNSAT core if `unsat-core=true` was on its command line from the start (`SiliconDebugSession.initVerifier` adds it for the debug session's own prover); a runtime `(set-option :produce-unsat-cores true)` is silently not equivalent and made the prover hang. Only assumptions replayed from the original obligation or added via `:instantiate`/`:witness` (both go through `debuggerAssume`) are labeled; a free assumption added with `:assume`/`:af` is not (`evalAssumption` calls `debuggerAssume` with a null `DebugExp`, since the top-level one does not exist yet at that point), so it never shows up in a later core. Two more debugger+dependency-analysis crashes were found on 2026-11-25, from a real user-reported crash on a program with quantified field permissions (`verify-this-2026.vpr`, a binary-search-style loop over an array modeled as a domain): `quantifiedChunkSupporter.removePermissions` registers a fully depleted quantified chunk with the analysis via `withPerm(ch, permsTaken, None, ...)`, hardcoding `None` for the chunk's permission expression instead of the already-computed `permsTakenExp`, which crashed in `QuantifiedFieldChunk.permExp` once the chunk's own `conditionExp` was `Some`; and `evalFieldAccess`'s infeasible-path shortcut (only reachable with the analysis on) built a dummy fresh variable via `Decider.fresh(sort, None)`, crashing on `pType.get`. Both are the same root cause as the earlier `callArgumentBindings` fixes: code from PR #1028 that was never tested together with `--enableDebugging`. |
| `evaluate` (Debug Console, watch expressions) | The commands of `ConsoleCommand`: `:prove`, `:assert`, `:assume`, `:remove`, `:instantiate`, `:witness`, `:reset`, `:solver`, `:timeout`, `:set`, `:text`, `:counterexample`, `:help`. Anything else is a Viper expression, which is checked in the current state (`SiliconDebugSession.assertText`): the result is `holds` or `does not hold`. After a command that changes the obligation, the adapter sends `invalidated` (or `stopped` again, for clients that do not support `invalidated`). |
| `evaluate`: `:fold`, `:unfold`, `:case` | Fold or unfold a predicate instance (e.g. `:unfold list(x@1)`) in the current proof obligation, as if the statement was executed at that point; this happens on the obligation's own prover (`SiliconDebugSession.foldText`). Unfolding a predicate with a conditional body produces one case per feasible branch; `:case n` switches between them. A fold that fails reports why and leaves the obligation as it was. Since the heap changed but the obligation's assertion is the one evaluated before, the Assertion scope is then labelled "(before fold/unfold)". `:prove` checks the failed assertion (the node the error points to) again in the current state anyway: it evaluates or consumes it on the obligation's prover, and a failure comes with a counterexample of the current state (`SiliconDebugSession.prove`). Only if the node cannot be checked on its own (e.g. because it refers to variables bound in a surrounding quantifier) is the recorded term of the failed check proved instead. The IDE offers "Unfold this predicate" on the predicate chunks of the Heap scope (custom request `viperFold`), using VS Code's `__vscodeVariableMenuContext` (see `DapModel.MenuContextVariable`). |
| `evaluate`: `:assume`, `:assert` with permissions | An impure assertion, e.g. `:assume acc(x.f) && x.f > 0`, is type-checked like the assertion of an `inhale` and executed as `inhale` (`:assume`) or `assert` (`:assert`) in the current state (`SiliconDebugSession.addImpureAssumption`), on the same path as `:fold` and `:unfold` (`execStatement`): new chunks and assumptions are marked as added by the command, a conditional assertion yields cases, and an outcome whose state is infeasible (e.g. two full permissions to `x.f`) is dropped. Pure expressions keep the evaluator path. |
| `evaluate`: `:remove` | Remove assumptions by id and chunks of the current heap by handle, e.g. `:remove 12, h3` (`SiliconDebugSession.remove`, which parses both with `parseRemovalTargets`). A chunk is removed from the state's heap (`ProofObligation.removeChunks`); what was known about its value stays among the assumptions, so a check of `perm(...)` may hold afterwards although it does not in the program. Removed program chunks appear in "Removed in debugger". The custom request `viperRemoveAssumptions` takes `ids` and `chunks` (the numbers `n`). |
| `evaluate`: `:instantiate` | Instantiate a universally quantified assumption with values, e.g. `:instantiate 12 3, x.next`, when no trigger makes the prover do it (`SiliconDebugSession.instantiate`). The values are evaluated in the current state and replace the first bound variables (fewer values than variables leave the instance quantified over the rest); the instance is added to the assumptions as "instance of [12] with ...". This is sound: the instance follows from the quantifier, on the term level, so it does not depend on the current heap. A quantifier nested in an implication (e.g. among the path conditions of a join) gives an instance under the implication's condition; one nested in another quantifier cannot be instantiated on its own. Removing the quantifier removes its instances. The IDE offers "Instantiate this quantifier" on such assumptions, which have the menu context `quantifiedAssumption`. |
| `evaluate`: `:witness` | Obtain a witness of an existentially quantified assumption, e.g. `:witness 12` for `exists i: Int :: P(i)` (`SiliconDebugSession.obtainWitness`): a fresh constant per bound variable, which is added to the Store as `i_witness@1` (the name to use in expressions), and the assumption `P(i_witness@1)`. This is sound because nothing else is known about the constant. The witness can then be used like any value, e.g. to instantiate a forall. As for instances, it is removed with the quantifier, and a guarding implication guards it, too. `:instantiate` refuses an exists, and `:witness` a forall. The IDE offers "obtain a witness" on assumptions with the menu context `existentialAssumption`. |
| `continue` | Lets a paused verification go on; once it has finished, goes to the next verification error. |
| `next`, `stepIn`, `stepOut` | Let a paused verification go on to the next statement the same verifier executes: on the same path, or on the next path once this one is explored. Steps also stop before the next specification that is checked. `stepIn` stops at the next statement, and at the precondition of a call; `next` skips the statements of `package` proof scripts that start after the current statement, and the preconditions of calls; `stepOut` also skips the rest of the current proof script, and continues outside of one. Once the verification has finished, there is nothing to step. |
| `pause` | Pauses the running verification before the next statement it executes, or the next specification it checks. |
| `disconnect`, `terminate` | Close the session. If the server closes it (e.g. because the file was edited), the adapter explains why in the Debug Console and sends `terminated`. |

The IDE offers the console commands from menus as well, using custom requests: `viperCommand` (any console
command), `viperRemoveAssumptions`, `viperGetPrintConfig`, `viperSetPrintConfig` and `viperGetText` (the obligation
as the CLI prints it). See `client/src/debug/DebugCommands.ts`.

### Breakpoints

Silicon's executor calls a `DebugHook` (`silicon/src/main/scala/debugger/DebugHook.scala`) before every statement
it executes. ViperServer installs one in the `Silicon` instance of a debug run: `DebugSessionRegistry.start`
passes it to `ViperServerService.startDebugVerification`, which hands it via `ViperCoreServer.verifyForDebugging`,
`VerificationWorker` and `ViperBackend` to `Silicon.debugHook`.

The hook is Silicon's `DebugRunController`. When the verification starts, it resolves the breakpoints against the
program as it is executed (`BreakpointResolver`): a breakpoint stops at the first executed statement on or after
its line within the same method, since conditionals and loops are not executed as statements. When a verifier is
about to execute such a statement, the controller opens a `SiliconDebugSession` on the current state
(`openPausedState`), tells the adapter (`DebugRunListener.paused`) and blocks the verifier until `resume` or
`abort`. The session has a prover of its own, so whatever the user does with the paused state has no effect on
the verification; it is closed when the verification continues.

A breakpoint on a line of a precondition, postcondition or loop invariant (of a method) stops before a top-level
conjunct of it is checked: the first one that starts on that line, or else the last one before it. It stops
wherever Silicon checks the conjunct, not where it assumes it: a precondition at every call of the method (in the
caller, with the callee's parameters in the store), a postcondition at the end of the method, and a loop invariant
on entry to the loop and after the loop body. For this, the consumer reports every top-level conjunct it consumes
to the hook (`DebugHook.beforeCheck`, called in `consumer.consumeTlcs`), and the controller pauses if the
conjunct's position is one that a breakpoint resolved to (`BreakpointResolver.specification`). The paused session
is opened with `openPausedCheck`: its obligation's assertion is the conjunct, so `:prove` tells whether the check
will succeed, and the user can try what makes it succeed (e.g. an unfold) before the verification makes it.

Silicon explores the paths of a method one after another, so a breakpoint is hit once for every feasible path
that reaches it, and a loop body once per path rather than once per iteration. The debug run uses a single
verifier, no parallel branches and no timeout (see `ViperServerService.debugArgs`), so that only one path is
paused at a time. Closing the session, e.g. because the file was edited, aborts a paused or running debug run
via `DebugRunController.abort`.

Steps are counted in statements Silicon executes and specifications it checks, and nesting only exists inside
`package` proof scripts: conditionals and loops become control flow, and method calls are verified modularly, so
the only thing to step into at a call is the check of its precondition. `BreakpointResolver.depth` gives the number
of proof scripts a statement is nested in; specifications are at depth 0.

`SymbolicExecutionRules.createFailure` reports failures to the hook (`DebugHook.failed`), but only final ones:
Silicon verifies some assertions twice, first without and then with additional heap consolidation, and a failure
of the first attempt (`!State.isLastRetry`) is not an error.

Note that LSP4J finds the methods of a service by their annotations, including those on the forwarders Scala
generates for inherited default methods. Since DAP methods, unlike LSP methods, have no segment that tells such
copies apart, ViperServer is compiled with `-Xmixin-force-forwarders:false` (see `build.sbt`).

## Versioning

ViperServer's version is bumped to `3.3.0` for the debug adapter (`3.2.0` had an earlier, LSP-based version of
the debugger). The IDE's `MIN_SERVER_VERSION` is deliberately *not* raised, so the extension keeps working with
the older ViperServer release it pins in `client/viperserver-version`; instead the client refuses to start a
debug session against a server older than `MIN_SERVER_VERSION_FOR_DEBUGGER`. Once a release containing the
debugger exists, bump `client/viperserver-version` to it.

## Counterexamples

A counterexample is a model of the assumptions in which the assertion does not hold — that is, a model of
exactly the proof obligation the debugger is looking at. It is therefore not a separate feature but a second
view of the same session, and it follows the session: when the user adds or removes assumptions, the next
counterexample satisfies the new ones.

How it is obtained:

- **For the original failure**, the debug run itself computes one. `SymbolicExecutionRules.createFailure`
  attaches it to `SiliconDebuggingFailureContext.counterExample`, and `openObligation` picks it up.
- **For the current state**, `SiliconDebugSession.prove` extracts one from the prover: `assertUsingPushPop`
  already stores the model of a failed assertion (`retrieveAndSaveModel`), so after a failed proof attempt the
  session builds a `SiliconMappedCounterexample` from the obligation's symbolic state and that model —
  the same construction Silicon uses when it reports a verification error.

Any change to the assumptions marks the counterexample `stale` rather than dropping it, so the IDE can keep
showing the old values while making clear that they no longer match.

`CounterexampleModelBuilder` turns the `ExtractedModel` of a mapped counterexample into the same `DebugNode`
trees the obligation uses, grouped into sections: the values on return, the values at each labelled (old)
state, the domains and the functions of the model. Only `--counterexample=mapped` has that structure; other
kinds fall back to their textual representation.

The debug run therefore adds `--counterexample mapped --exhaleMode 1` (controlled by the
`viper.debugger.counterexample` setting). The more complete exhale mode keeps permissions in the heap, which
is what makes the heap part of a counterexample informative.

## A Silicon bug this uncovered

`SymbolicExecutionRules.withExp` used to be a `lazy val` reading `Verifier.config.enableDebugging()`. The rules
are singleton objects, so the value was fixed by the *first* verification in the JVM. That is harmless for the
command line (one verification per process) but meant that in a server, `--enableDebugging` had no effect
as soon as any verification had run without it: the symbolic execution then produced states whose expressions
were missing and crashed with `NoSuchElementException: None.get`. It is now a `def`. If you add further
`enableDebugging` checks, make sure they are not cached across verifications.

## Known limitations

1. **One session at a time, for the whole server.** Silicon keeps the configuration of the most recently
   created verifier in the global `Verifier.config`, and the frontend state the debugger needs for typechecking
   user input in the global `FrontendStateCache`. A concurrent verification would silently change the meaning
   of a live session, so running verifications are stopped before a session starts, only one session may exist
   at a time, and no verification is accepted while a session is being started or is open.
2. **The `FrontendStateCache` race is only mitigated, not fixed.** While a session is being started, the
   registry refuses to start verifications and parse/typecheck runs; but nothing prevents a second client from
   parsing a file in that window. Fixing this properly means snapshotting the frontend state after AST
   construction and handing it to the `Silicon` instance instead of reading the global.
3. **The debug run is a second verification.** Its failures can differ from those of the run whose diagnostics
   the user clicked on (branch parallelisation, prover randomness, timeouts), which is why failures are matched
   by position and message rather than by index.
4. **`--select` changes the program.** Verifying only the failing member is much faster, but the chopped
   program is not the one the diagnostics came from. If the error is not reproduced, the whole file is verified
   instead.
5. **Memory.** Each debuggable failure retains a live `State` (store, heap, all old heaps) and a `Verifier`,
   and the obligation retains the whole assumption graph. Closing a session is what releases this.
6. **Carbon is not supported.**
7. **Evaluating user input is best-effort.** Expressions are evaluated with `evaluator.eval3` against a state
   reconstructed from a finished run; heap-dependent functions, magic wands and quantified permissions may fail
   to evaluate or give misleading results.

## Testing

- `src/test/scala/viper/server/core/DebugSessionSpec.scala` drives a session through `DebugSessionRegistry`:
  starting a session for an error, proving, adding assumptions, expanding nodes, changing the print
  configuration, and verifying normally afterwards.
- `src/test/scala/viper/server/core/DebugAdapterSpec.scala` connects a DAP client to `DebugAdapterServer` and
  goes through DAP's initialization sequence like VS Code does, then inspects scopes and variables and runs
  Debug Console commands. `ConsoleCommandSpec` tests the parsing of those commands.
- The Silicon CLI can be exercised directly:
  `java -Xss128m -cp <silicon classpath> viper.silicon.SiliconRunner --enableDebugging <file.vpr>`
- viper-ide has `client/src/test/3_debugger.test.ts` for the IDE side.

Note that the interesting failure modes only appear once *another* verification has run in the same server,
so a test that debugs the very first verification of a JVM proves little. `DebugSessionSpec` and the IDE tests
both cover that case.

To try the whole stack locally, build `viperserver.jar` with `sbt assembly` and point VS Code at it:

```jsonc
"viper.buildVersion": "External",
"viper.viperServer.serverJars": ["/path/to/viperserver/target/scala-2.13/viperserver.jar"]
```

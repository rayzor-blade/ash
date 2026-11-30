# The wasm target

```sh
ash --build game.wasm --target wasm32-wasip1 game.hl
```

ash compiles HL bytecode to a WebAssembly module. The AIR passes are the ones
the native target uses, and a direct emitter with no LLVM turns AIR into a
wasm32 object: AIR → wasm32 object → link.
The linker is built into `ash`, and the libc was joined into the runtime
object at build time, so the command above needs no other toolchain. The
target is `wasm32-wasip1`; a browser runs the same core module through a
WASI preview-1 shim.

What works: the language, the standard library, exceptions (a `try` is a
wasm exception handler, a throw a `longjmp`), `sys.thread` threads that block and resume inside the module
(`ASH_WASM_FIBERS=1`), real parallel threads via Workers or wasmtime
threads, sockets through host imports. Native `.hdll` files do not load; a
library ships a `.wasm` side module instead ([hdlls.md](hdlls.md)), and Haxe
code that needs a native library guards it with `#if wasm`.

## Running the result

The module is a library, not a command. It exports `main` and
`ash_module_init` and imports what a sandbox cannot do for itself. A **host**
instantiates it and supplies those imports.

Two hosts ship with ash, both in `crates/ash_wasm_runtime`:

- **`ash run game.wasm`**, a wasmtime host built into `ash`, runs the module
  from a terminal. The conformance suite runs the same host as the
  `ash-wasm-run` binary, which starts threads only when given `--threads`.
- **The browser host** (`crates/ash_browser`): the same contract behind a
  WASI shim, with Workers for threads and WebSocket for the socket client
  half. A wasm build writes a page for it beside the module, and
  `ash serve <dir>` serves that directory with the headers a threaded module
  needs. `examples/browser/README.md` explains the page.

[host-abi.md](host-abi.md) is the contract for writing your own host: the
imports, the socket API, and the one import every host must supply.

## Inspecting a module

```bash
ash wasm game.wasm             # functions, indirect call sites, tables, exports, imports
ash wasm --validate game.wasm  # exit non-zero and name what a host would still have to supply
```

Imports are grouped by who provides them: the program itself, WASI, or the
host. `ash wasm` uses ash's own parser, so a build machine needs nothing
installed.

## Size

Only reachable code is emitted, which drops about a third of a module.
Reachability is generous on purpose: all data is kept, so any function whose
address appears in data survives, because compiled code calls most of the
runtime through tables built in data. Debug sections are dropped.

A hello world is a few megabytes, nearly all of it runtime. A library
compiled into the runtime is in every module whether used or not, which is
why SQLite became a side module, which took a hello world from 3.96 MB to
2.29 MB.

## SIMD

Modules are built with the SIMD128 proposal on, so vector code runs as v128
instructions: the `ash-simd` value types, and loops that the optimiser widens.
Every current engine supports it (wasmtime, V8, SpiderMonkey,
JavaScriptCore). `ASH_WASM_SIMD=0` at build time leaves it off for an engine
that does not; the same code then runs lane by lane.

## Threads

`sys.thread` on wasm is built from two mechanisms, and a program gets real
parallelism in a browser by using both:

- **Agents** (`--target wasm32-wasip1-threads`): each Haxe thread is another
  instance of the same module over shared memory, on an agent of its own — a
  Worker in a page, an OS thread under wasmtime — and they run at the same
  time on separate cores.
- **Fibers** (`ASH_WASM_FIBERS=1` at build time): a thread blocked in
  `Deque.pop(true)`, a lock or `Sys.sleep` suspends inside the module and
  resumes where it stopped. Every agent has its own instance, so its own
  fiber state and its own scheduler; fibers on different agents suspend and
  resume independently of each other.

Built with both, Haxe threads are fibers spread over agents: one agent per
thread for as many agents as the host gives, in parallel, each able to block
without stopping the others. A thread created when no agent is free runs as a
fiber on the main scheduler and takes turns there. `examples/browser/` runs
four threads this way in a page, one Worker each.

| build | threads run | a blocking thread |
|---|---|---|
| `wasm32-wasip1` | one at a time, each body run to completion | cannot block: waiting on another thread hangs |
| `wasm32-wasip1` + fibers | taking turns on one agent | suspends; the others run |
| `wasm32-wasip1-threads` | in parallel, one agent each | waits on its own agent; the others run |
| `wasm32-wasip1-threads` + fibers | in parallel, one agent each | suspends; the others run |

A page needs cross-origin isolation (COOP/COEP) for shared memory. A Worker
created from inside a synchronous wasm call never loads, so the page starts a
pool of Workers before the program runs: one fewer than the number of cores. If
a thread finds no free Worker in the pool, the page that `ash --build` writes
creates one while the program runs. A custom page that does not offer this runs
the thread on the main scheduler. A thread that blocks there outside the
runtime, for example inside a native library, never returns control to the
program. A thread that another thread starts still gets no Worker in a page.

Design and measurements: [internals/wasm-fibers.md](../internals/wasm-fibers.md),
[internals/wasm-threads.md](../internals/wasm-threads.md).

## Conformance

1,186 of the 1,195 Haxe suite cases are in scope for wasm and all pass. Nine
cases are out of scope: eight need the `fmt` HDLL's compression and hashing
primitives, and `unit.spec.sys.net.TestSocket` passes only on a host that
implements the socket imports.

## Non-goals

- The target does not interpret HL bytecode; it emits compiled wasm.
- It does not load native `.hdll` files in a sandbox.
- It does not replace the native tiers; the same program runs natively
  through the interpreter, the JIT or an AOT binary.

## Internals

Contributor material on the pieces that make this work is under
[docs/internals/](../internals/): the 32-bit ABI, exceptions and `setjmp`, the
fiber transform, and shared memory.

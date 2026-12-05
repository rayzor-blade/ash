# Ahead-of-time compilation

`ash --build` compiles a HashLink program to a native executable or a wasm
module. The result contains no bytecode and no interpreter, and nothing compiles
at run time.

The compile work moves to the build. A large program gets a full optimizing
compile, where a JIT promotes hot functions while the program runs. The native
sections below describe that cost and the options and variables that control it.

## Native

The input, `prog.hl`, is the HashLink bytecode of your program.

```
ash --build prog prog.hl
./prog
```

`ash` emits the code, links it and finds the runtime on its own. It looks beside
the `ash` binary first, then in the usual library directories.
`--runtime <path>` or `ASH_RUNTIME` names a runtime directly.
`--emit-aot prog.o` stops at the object file, for a caller that links the
program itself.

### Programs that load HDLLs

An HDLL is a HashLink native library. An HDLL and the program must share one
runtime. Two copies in one process mean two garbage collectors, and the process
crashes as soon as one meets the objects of the other. `ash` detects that the
program loads HDLLs and links the runtime as a shared library. It stages the
library beside the executable under both names that an HDLL can import:
`libhl.1.dylib` (HashLink 1.x builds) and the bare `libhl.dylib`.
`--abi-version 2` stages `libhl.2.dylib` for HDLLs built against HashLink 2.

You supply the `.hdll` files. An AOT binary looks for them in its own directory
and then in the working directory. It looks in no other place.

If no runtime is installed anywhere, `ash` writes out the copy that it carries
inside itself. A machine that never built the workspace can still build a
program.

The reverse case fails on purpose. If you link a program that loads no HDLL
against the shared runtime, the link stops with
`fixup error ... does not have address`. `ash` emits such a program in static
mode. The program links the static runtime, `libash_std.a`, and references it
directly.

### Build time and memory

For a native target, ash splits the program into shards and works on them across
threads. Each shard keeps a slice of the functions, reduces the rest to
declarations, and runs the LLVM optimizer and code generator on its slice. ash
writes the object that holds the program's data itself. `--build` hands every
object to the linker at once. `--emit-aot` joins them into the one object file
that it writes.

An 8,577-function game on a ten-core Apple M-series machine:

| shards | wall clock | peak memory |
|---|---|---|
| 1 | 350 s | 2.5 GB |
| 2 | 57 s | 3.0 GB |
| 4 | 42 s | 4.3 GB |
| 8 | 45 s | 4.9 GB |

One shard is the single-module path. There the optimizer sees all 9,021 bodies
at once, and its cost grows faster than linearly with the size of the module.
Splitting in two cuts the work by six, and not by the two that parallelism alone
gives. Beyond two shards the gain is ordinary parallelism. It flattens because
every shard reads the whole program before it discards what it does not own.
Memory grows with the shard count for the same reason.

The default is half the cores of the machine, limited to the range 2 to 6. On a
machine with little memory, set `ASH_AOT_SHARDS=2`. For the smallest footprint,
set `ASH_AOT_SHARDS=1`.

### Persistent AIR reuse

AIR is the intermediate representation of ash. Native and wasm builds cache the
lowered and optimized AIR of each function on disk, with a budget of 512 MiB.
These options control the cache:

- `--air-cache-stats` reports reuse and stage timings.
- `--air-cache-dir PATH` selects a directory.
- `--air-cache-mb N` changes the budget.
- `--no-air-cache` turns the on-disk cache off.

`ash air-cache` inspects the cache, and `ash air-cache --clear` empties it. A
change to the compiler, target, ABI, profile, options or dependencies
invalidates the cached entry.

A native build still runs LLVM IR emission, optimization, code generation and
linking each time. A wasm build still runs the direct emitter and the link. The
[Ashui measurements](wasm/air-cache-build-times.md) show the cost of those
stages separately. They were taken while wasm builds still used LLVM. [The cache
contract](debugging.md#persistent-air-cache-for-aot) has the details of
invalidation and the matching environment variables.

### Optimization options

`-O0`, `-O1`, `-O2`, `-O3`, `-Os` and `-Oz` select the LLVM IR optimization
level and the matching codegen level. The long form is `--opt-level`. `-Os` and
`-Oz` set size attributes and use codegen level 2. AIR keeps its own level,
normally 3. Its inlining and allocation removal therefore work independently of
the LLVM options.

| Option | Controls |
|---|---|
| `-O`, `--opt-level 0\|1\|2\|3\|s\|z` | LLVM IR pipeline and matching codegen effort (native targets) |
| `--air-opt-level 0\|1\|2\|3` | AIR lowering and optimization level (native and wasm targets) |
| `--codegen-opt-level 0\|1\|2\|3` | Override machine codegen effort independently of `-O` (native targets) |

The direct emitter makes a wasm build, not LLVM, so `-O` and
`--codegen-opt-level` do not change its output. `--air-opt-level` does. The
[LLVM WASM research](wasm/llvm-build-times.md) measured codegen levels on wasm
builds from before the direct backend.

Examples:

```sh
ash -O1 --build app app.hl
ash -Oz --build app app.hl
ash --air-opt-level 0 --build app.wasm --target wasm32-wasip1-threads app.hl
```

An option overrides the matching environment variable. With no options, the
defaults and the environment variables apply. A selected `-O` also overrides
`ASH_AOT_CODEGEN_LEVEL`, unless you give `--codegen-opt-level`. The options
apply to `--build` and `--emit-aot`. They belong to one build, and the shard
workers inherit them. Library callers can use `emit_aot_with_options`. It leaves
existing `AotRequest` values and `emit_aot` calls unchanged.

### Build variables and flags

| variable | effect |
|---|---|
| `ASH_AOT_SHARDS=N` | shard count. If a sharded build misbehaves, try `1` first, the single-module path |
| `ASH_AOT_CODEGEN_LEVEL=0..3` | LLVM machine-codegen effort for native builds (default 3), independent of AIR and IR optimization. A wasm build ignores it |
| `ASH_AOT_NO_OPT=1` | skip the optimizer. The build is fast and stacks are readable, and the code is much slower |
| `ASH_AOT_DUMP_IR=<path>` | write the LLVM IR. A directory receives `module.ll`, and any other path is the file itself. The IR of each shard goes beside it |
| `ASH_LLVM_PASSES=<spec>` | replace the optimizer pipeline (`default<O2>` and others). `off` skips it |
| `ASH_AIR_LEVEL=0..3` | how much work the AIR optimizer does before LLVM sees the code |
| `ASH_AIR_NO_WIDEN=1` | turn off loop widening, the one AIR pass that rewrites arithmetic |
| `ASH_MIDDLE_END_LOG=1` | report how many functions were shielded from the optimizer |
| `ASH_AOT_NO_STATIC_DEVIRT=1` | do not guess method-call targets from the classes that the program instantiates. Only a `--pgo` profile devirtualizes. Applies to native and wasm targets. Safe to use, but slower on monomorphic dispatch |
| `ASH_WASM_DIRECT=nopolls,noshadow` | wasm targets only. The direct AIR-to-wasm backend builds every wasm target, with no LLVM module. `nopolls` leaves out the safepoint test at loop heads, and `noshadow` leaves out the shadow frames. Both are measurement switches, and a module built with either can run incorrectly. Any other value is an error |

The build also takes these flags:

- `--target <triple>` cross-compiles. A build with `--target` is for a generic
  CPU. This holds for the triple of the build machine too. Native cross targets
  use one shard, because the `ld` of the build machine reads one object format.
  A wasm build has no shards, because the direct emitter writes one object.
  [Cross-compiling](#cross-compiling) lists the triples that a build accepts.
- `--allow-refused` lets the build go on past a function that ash cannot lower.
  That function becomes a throw at the point where the program reaches it.
  Without the flag, the build stops at such a function.
- `--pgo=<profile>` devirtualizes from a call-site profile. To record the
  profile, run the program once with `ASH_AOT_PROFILE_OUT` set. Every guard
  checks its target again, so a stale profile costs one compare. The `=` is
  required.

### Reading the emitter's output

```
[aot] lowering 17279ms total; slowest:
[aot] sharding: 9021 bodies, 4 shards, shielded 51, stream 61 MB, prepared in 2388ms
[aot] shard 0: kept 2828, carried 3031, stripped 3162, swept 58406, folded 30169, declared 57996; prepare 2982ms, middle end 6656ms, codegen 7639ms
[aot] data object: 9021 bodies stripped; prepare 547ms, codegen 369ms
```

- `lowering` is the step from bytecode to LLVM IR. It is the work of ash itself,
  on a single thread, and it sets the minimum build time.
- `shielded` functions stay out of the optimizer because they catch exceptions.
  A trap is a `setjmp`, and a local that the optimizer promoted out of memory
  has an indeterminate value after the jump.
- In the line for a shard, `kept` is the bodies that the shard emits, and
  `carried` is the small bodies that it can inline but does not emit. `stripped`
  is what ash reduced to declarations, and `swept` is what ash deleted as
  unreachable. `folded` is data that the shard can read, and `declared` is data
  that it can only reference.
- `prepare` is mostly the time to read the stream, which every shard reads in
  full. This is the reason that more shards stop helping.

### Exception stacks

`haxe.CallStack` works in an AOT binary. Every function keeps its frame pointer.
At startup the object code that ash emits registers a table of body addresses
and Haxe names. The runtime walks the chain of frames through that table.

Stacks survive stripping, because the table is the primary source. Do not strip
the binary anyway. The runtime consults `dladdr` to keep its own frames out of
the trace, and without symbols that filter stops working. Optimized builds show
fewer frames than unoptimized builds, because inlining removed them.

### Troubleshooting

| symptom | cause | fix |
|---|---|---|
| `fixup error ... does not have address` at link | a static-mode object linked against the shared runtime | link the static `libash_std.a`, or emit a program that loads HDLLs |
| `Native library 'ssl' not loaded` at startup | the `.hdll` is not beside the binary or in the working directory | copy the HDLLs next to the binary |
| `no LC_RPATH's found` while an HDLL loads | the binary has no rpath for its own directory | build with `--build`, which adds it |
| GC crash shortly after an HDLL loads | two runtimes in one process | link the shared runtime and stage `libhl` beside the binary |
| `ld -r failed` | shards emitted for a foreign object format | ash guards against this. If the error appears anyway, set `ASH_AOT_SHARDS=1` and report it |
| build killed, machine swapping | too many shards for the memory | lower `ASH_AOT_SHARDS` |
| a wrong answer in the AOT binary only | a bug in the optimizer or in lowering | bisect: set `ASH_AOT_SHARDS=1`, then `ASH_AIR_NO_WIDEN=1`, then `ASH_LLVM_PASSES=off`, then `ASH_AOT_NO_OPT=1` |

`cargo test -p ash --test aot_smoke` compiles a corpus with `--build` and
compares the output of each binary with the output of the JIT, byte for byte.

### Limits of an AOT binary

An AOT binary has no tiers, no on-stack replacement and no hot reload. The
call-site profile is advisory. There is no bytecode in the binary, so you cannot
reload anything into it.

### Cross-compiling

`--emit-aot out.o --target <triple>` writes an object for another architecture.
To link the object, you need the toolchain of that architecture and a runtime
built for it.

The release binary registers the LLVM backends for the targets that ash claims:
x86 (64-bit and 32-bit), AArch64, ARM, RISC-V 32 and 64, PowerPC64LE and s390x.
`cargo test -p ash --test cross_targets` emits an object for each of them and
checks its ELF header, so a test gates each of those triples. wasm32 is not an
LLVM target here. The direct backend builds it, and the `wasm_target` tests
cover it. A triple outside the set fails with `no target for <triple>`.

The `-dev` tarballs (`ash-linux-x86_64-dev`, `ash-macos-aarch64-dev`, and
`ASH_DEV=1` on the install line) are the same ash built with
`--features all-targets`. The feature registers every backend that the LLVM in
the build supports, such as MIPS, LoongArch, SPARC and Hexagon. ash only emits
those objects and does not check them. If a binary is that build,
`ash --version` says `(all LLVM targets)`. The default build leaves the extra
backends out, because their instruction tables are a third of the binary. The
`-dev` tarballs and the `--dev` option are unrelated.

```
curl -fsSL https://ash.rayzor.tech/install.sh | ASH_DEV=1 sh
ash --emit-aot game.o --target mips64el-unknown-linux-gnuabi64 game.hl
```

## Android and iOS

`--build` links a program for a phone with only the platform SDK. No variable is
required.

```sh
ash --build app --target aarch64-apple-ios-sim app.hl
ash --build app --target aarch64-linux-android app.hl
```

ash looks for the `libash_std.a` of the target in `<ash directory>/<triple>/`,
as it does for the other cross runtimes, and links it into the program. The
release bundles these runtimes. Every tarball carries the Android ones
(`aarch64-linux-android`, `armv7-linux-androideabi` and `x86_64-linux-android`).
The macOS tarballs carry the iOS ones (`aarch64-apple-ios`,
`aarch64-apple-ios-sim` and `x86_64-apple-ios`), because only a Mac can link for
iOS. A source build has none of them. The last item of this list shows how to
build one. Put the runtime in `<ash directory>/<triple>/` or name it with
`--runtime`.

- iOS uses the compiler and the SDK of Xcode, which ash finds with `xcrun`. The
  device (`aarch64-apple-ios`) and the simulator (`aarch64-apple-ios-sim` and
  `x86_64-apple-ios`) need different outputs. The object records which one it is
  for. `IPHONEOS_DEPLOYMENT_TARGET` sets the minimum version, and the default is
  14.0.
- Android uses the clang of the NDK. ash finds the NDK at `ANDROID_NDK_HOME`. If
  that is not set, ash looks for the newest NDK under `ANDROID_HOME` or
  `ANDROID_SDK_ROOT`. If it finds none there, ash looks for the newest NDK under
  the default SDK location of Android Studio. `ASH_ANDROID_API` sets the API
  level, and the default is 24.
- ash links the static runtime into every phone program, whether or not the
  program names HDLLs. A phone has no library to open beside the program. ash
  ignores a bare `CC` for these targets, because `CC` names the compiler of the
  build machine. `ASH_LINKER_<triple>` still overrides the driver.
- A program cannot open an HDLL on a phone. Pass each library the program
  needs as `--native-lib libfoo.a` (repeatable), and ash links the whole
  static library into the program. At startup the program finds each primitive
  it calls through the library's `hlp_<name>` entry, the same entry an HDLL
  exports. If no library defines that entry, calling the primitive raises an
  error, and a program that never calls it runs normally. Build the library
  for the same target as the program.
- A Rust static library contains its own copy of the standard library. Two
  copies in one link both define `rust_eh_personality`, and Apple's linker has
  no option to accept the duplicate. When a program links a Rust library with
  `--native-lib`, ash first merges that library into one object that keeps only
  its C interface global. If the runtime exports the same internals, ash merges
  the runtime into the same object. On Apple targets, one more symbol stays
  visible to the link. It is the personality routine, which Rust uses to unwind
  a panic. Apple's linker accepts only a few of these routines in a program, so
  the link keeps one copy for all the libraries. The merge needs tools that the
  SDK already provides: the compiler driver and `nm` of Xcode, or `llvm-nm` and
  `llvm-objcopy` of the NDK.
- On iOS, UIKit owns the main thread and calls the app once per pass of its
  loop. When the program links a window host such as hlwindow, `main` therefore
  hands the program to the loop of that host, `xwindow_run_turns`. The program
  becomes a fiber on the main thread, and each turn of the loop resumes the
  fiber. When the program waits on a window and has nothing to return, the host
  suspends the fiber until the next turn. When the entry of the program returns,
  the process exits with its status. A program that links no window host runs on
  the main thread, as it does on every other target.
- On Android, the `android_main` of hlwindow calls the `xwindow_main` that ash
  defines, and the program runs on the thread of the activity. When the entry of
  the program returns, `xwindow_main` returns, and the host then finishes the
  activity. Android can call `android_main` again in the same process, but the
  runtime cannot start a second time. In that case the process exits, and
  Android starts the activity again in a new process. `Sys.exit` also ends the
  process, and Android then starts the activity that is in front again. To quit
  an app, return from the entry.
- ash writes an executable, which runs under `xcrun simctl spawn` and
  `adb shell`, or an Android shared library (described in the next item). It
  does not write an app bundle or an APK. A UIKit app needs a bundle. Put the
  executable and an `Info.plist` in a `.app` directory, and install the
  directory with `xcrun simctl install`.
- An Android app loads a shared library, not an executable. For an Android
  target, give `--build` a name that ends in `.so`:

  ```sh
  ash --build libmain.so --target aarch64-linux-android \
    --native-lib libhost.a app.hl
  ```

  The window host in `libhost.a` must define `ANativeActivity_onCreate` and an
  `android_main` that calls `xwindow_main`. The library exports only the names
  that Android looks up: `ANativeActivity_*`, `JNI_On*` and `Java_*`. If it
  exports none of them, the build fails. ash links `liblog` and `libandroid`.
  Name other system libraries in `ASH_LINK_ARGS`. If your host uses
  `android-activity`, set `ASH_ANDROID_API=26`, because the crate calls a
  function from API level 26. At the default level, 24, the link fails. For a
  `NativeActivity` app, put the file in the APK as `lib/<abi>/libmain.so` and
  name it `main` in the manifest.
- Build a runtime for each target. For iOS, run
  `cargo build --release -p ash_std --target aarch64-apple-ios-sim`. For
  Android, run
  `cargo rustc -p ash_std --target aarch64-linux-android --release --crate-type staticlib`,
  because building `ash_std` as a shared library needs the NDK as the linker of
  cargo. The C headers for the build come from the same SDK.

### Android app with hot reload

For an Android target, `--dev` builds a library for development. Unlike
`--build`, it does not compile your program ahead of time. The library holds the
ash VM and your program as bytecode, so the app that runs can take a new version
of the program.

```sh
ash --dev --target aarch64-linux-android --native-lib libhost.a app.hl
```

The command writes `libmain.so`, or the file that you name with `--build`. The
window host and your native libraries are the same as for a compiled app. ash
links the library for API level 26, and `ASH_ANDROID_API` changes the level. The
build compiles no code of your program, so it costs only the link. The program
runs on the interpreter and the Cranelift compiler, which makes it slower than a
compiled app. Use a compiled app for a release.

The build links the VM library, `libash_vm.a`. ash looks for it in
`<ash directory>/<triple>/`, and `--runtime` names another file. The release
bundles it there for each target. The targets are `aarch64-linux-android` and
`x86_64-linux-android`.

To build the VM library from source, name the NDK compiler as the linker for
this one command. `$NDK` is the NDK folder, and the folder under `prebuilt` is
`darwin-x86_64` on a Mac.

```sh
CARGO_TARGET_AARCH64_LINUX_ANDROID_LINKER="$NDK/toolchains/llvm/prebuilt/linux-x86_64/bin/aarch64-linux-android26-clang" \
  cargo rustc -p ash_vm --target aarch64-linux-android --release \
  --crate-type staticlib
```

At start, the app writes your program to `.ash/main.hl` in its files directory
and runs it from there. `Sys.programPath()` returns that path. To reload the
program in the app:

1. Write the new bytecode to a second file in the same directory.
2. Rename that file to the path that `Sys.programPath()` returns.
3. Call `hl.Api.checkReload()`.

The rules for what can reload are the desktop ones, in
[Hot reload](debugging.md#hot-reload). If a change cannot load, the app prints
`[hot-reload] reload refused:` and the reason on stderr.

A restarted app runs the last program that it received. The received program
stays in place until you install an app that carries a different program from
the app before it. The new program then replaces the received one. To run a
change that was refused, write the file and restart the app. If a received
program stops the app at start, install an app with a different program, or
clear the data of the app. An app that carries the same program as the app
before it, for example after you undo a change, keeps the received program.

A new version of the program can call each primitive of the libraries in the
app. If the program calls a primitive of a library that the app does not link,
the call raises an error.

### iOS simulator app with hot reload

`--dev` also builds a development app for the iOS simulator. The output is an
executable that holds the ash VM and your program as bytecode, as the Android
library does. As described above, you put the executable in an app bundle
yourself.

```sh
ash --dev --target aarch64-apple-ios-sim --native-lib libhost.a app.hl
```

The command writes `main`, or the file that you name with `--build`. The targets
are `aarch64-apple-ios-sim` and `x86_64-apple-ios`. The window host and your
native libraries are the same as for a compiled app. The VM runs the program
under the loop of the host, as a compiled app does. The VM library,
`libash_vm.a`, is in the macOS archive beside the runtime of each simulator
target.

At start, the app writes your program to `Library/.ash/main.hl` in its data
container. `Sys.programPath()` returns that path. The steps to reload the
program, the rules for what can reload, and what a restarted app runs are the
same as for Android.

`--dev` does not build an app for an iOS device. A device cannot create code
while an app runs, and the Cranelift compiler of the VM does that.

## Native libraries on a desktop

When a desktop program names an HDLL, the program loads it at run time and takes
the shared runtime. To ship one executable instead, pass each library as
`--native-lib libfoo.a` (repeatable):

```sh
ash --build app --native-lib libgreeter.a app.hl
```

Each library that the program names needs at least one primitive that an archive
defines. If that holds for every library, ash links the whole archive into the
program and uses the static runtime. The program finds each primitive through
the library's `hlp_<name>` entry, as on a phone. No `.hdll` and no `libhl` sit
beside the executable.

- A library that no archive defines a primitive for stays an HDLL. In that
  case ash keeps the shared runtime and ignores the archives.
- If an archive lacks a primitive that the program names, calling it raises an
  error. A program that never calls it runs normally.
- A Rust static library is merged first, as on a phone. On Linux this needs
  `llvm-objcopy` or `objcopy` on the search path.
- On Windows, the program loads its HDLLs, and `--native-lib` does not replace
  them.

## Cross-building between macOS architectures

A Mac links for either macOS architecture with Apple's linker. The macOS
tarballs carry the runtime for the other architecture beside the binary, so
this needs no other flag:

```sh
ash --build app --target x86_64-apple-darwin app.hl
```

The tarball for an arm64 Mac holds `x86_64-apple-darwin/libash_std.a`, and the
tarball for an Intel Mac holds `aarch64-apple-darwin/libash_std.a`. A source
build has neither. Build the runtime with
`cargo build --release -p ash_std --target x86_64-apple-darwin`, and put it
there or name it with `--runtime`. Pass `--native-lib` archives built for the
same architecture as the program.

## WebAssembly

```sh
ash --build game.wasm --target wasm32-wasip1 game.hl
```

ash needs no external toolchain. The linker is `crates/ash_wasm_link`, and the
build of ash joined the libc that it links against into the runtime object. The
command above works with `PATH` unset. ash looks for one file, the runtime
object `ash_runtime.o`. It looks in a directory that is named for the target and
sits beside `ash`, and then in the usual library directories. `--runtime` or
`ASH_RUNTIME` names the file directly.

The result is a library, not a command. It exports `main` and `ash_module_init`.
It imports what only a host can provide: WASI, fiber suspension and sockets. A
wasm module cannot switch its own stacks, so whatever embeds an ash program
suspends it. [wasm/README.md](wasm/README.md) describes the hosts and the import
contract.

ash emits only reachable code. It drops the functions that nothing calls, which
is about a third of a module. The reachability test is generous. ash keeps all
data. Compiled code calls most of the runtime through tables built in data, so
any function whose address is written anywhere survives. ash also drops the
debug sections.

ash links a static library the way a native linker does. `--native-lib` takes
wasm objects and `ar` archives of them, such as a Rust `staticlib` built for
`wasm32-wasip1` or `wasm32-wasip1-threads`. From an archive, ash links only the
members that the program needs. A member joins as soon as something already
linked refers to a symbol that nothing linked defines. ash then searches the
members that joined for the symbols that they refer to. The build output says
how many members each archive contributed.

A Rust library carries its own `std`. A member can therefore define a name that
the runtime already defines, such as `rust_eh_personality` or `errno`. The
earlier definition wins, and the code of the member uses it. If the runtime
defines the name, the definition in the runtime wins. Otherwise the definition
in the first archive wins. The build output lists the names dropped this way.
Two plain objects that define one name are an error. Only the definitions in an
archive give way.

A member can refer to a function that nothing defines and no host supplies, such
as `chdir` from `std`. The link turns that reference into a call that traps. A
program that never calls the function is not affected.
[wasm/host-abi.md](wasm/host-abi.md) lists the imports that a host supplies, and
they stay imports. When a member joins the link, the module imports only what
reachable code uses, so the unused functions of a member add no imports. An
archive that contributes no member changes nothing in the output. A
position-independent library also works. It reads the address of a function from
a wasm global. The linker gives that function a table slot and sets the global
to it.

A program finds the primitives of a library the way it finds those of an HDLL.
Each primitive that a library defines has an entry `hlp_<name>`. The entry takes
a pointer to a string pointer, stores the signature of the primitive through it,
and returns the function. When an archive defines that entry for a primitive
that the program calls, the program calls the entry once at start-up. It stores
the function in a data word, the slot of the primitive, and every call goes
through that slot. No `.wasm` side module has to sit beside the output, and the
build prints no warning about a missing one. If no archive defines a primitive,
the program looks for it in the side modules that the host loads at run time
([wasm/hdlls.md](wasm/hdlls.md)).

To build the runtime object for `wasm32-wasip1` from source, run these commands
in the root of the ash repository:

```sh
cargo build --release -p ash_std --target wasm32-wasip1
scripts/build_wasm_runtime.py
```

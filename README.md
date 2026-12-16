# contractor

**Stateful Haskell runtime contracts for unmodified C code.**

`contractor` lets you enforce rich, stateful API contracts—typestate machines, role/capability checks, cross-argument invariants, and exit-time leak audits—on ordinary C code using Haskell's type system and `STM`, **without modifying a single line of C**.

Your C files never include `<HsFFI.h>`, never call `hs_init()`, and never serialize arguments. You can compile the exact same C source standalone for bare-metal/release targets, or build/run it through `contractor` for CI, fuzzing, simulation, and hardened builds.

---

## How It Works

Given a C header (or `.c` file) and a Haskell contract module, `contractor` generates typed FFI shims plus a small ELF lifecycle bridge and compiles them into a dual-mode shared library (`.so`):

```text
  app.c (unmodified C)
    │
    ├─► calls dev_write(h, 0x0040, 99)
    │
    ▼   intercepted via linker `-Wl,--wrap` (contractor cc)
        OR dynamic loader `LD_PRELOAD`      (contractor run)
  libcontractor.so (Haskell + ELF bridge)
    │
    ├─► constructor boots GHC RTS automatically before main()
    ├─► wrap_dev_write inspects arguments & persistent STM TVar state
    │     ├─► Violation: logs/handles error and returns early (C never runs)
    │     └─► Allowed:   invokes `real h 0x0040 99` ──► driver.c runs
    └─► destructor runs `onExit` (auditing leaked handles/obligations) & hs_exit()
```

---

## Requirements & Building

`contractor` uses **only GHC boot packages** (`base`, `bytestring`, `containers`, `directory`, `filepath`, `process`, `stm`)—no external Hackage downloads are needed.

- **GHC** (9.4+) and **GCC / Clang** on Linux (`x86_64` ELF)

Build the `./contractor` CLI with [`lash`](lashfile):

```bash
lash build
```

Or compile directly with `ghc` / `cabal`:

```bash
mkdir -p .contractor/cli-build
ghc -Wall -O2 -isrc -iapp -odir .contractor/cli-build -hidir .contractor/cli-build app/Main.hs -o contractor
# or: cabal build
```

---

## Quickstart

### 1. Scaffold a contract module from a C header

```bash
./contractor init examples/driver.h -o MyContracts.hs
```

This parses `examples/driver.h` and generates a standalone, HLS-friendly Haskell module with pass-through `wrap_<fn>` hooks, an `STM` state container, and an `onExit` hook. Delete any `wrap_<fn>` hooks you don't need—`contractor` only intercepts symbols that have a `wrap_<fn>` binding in your module.

### 2. Define your stateful contract rules

See [`examples/DriverContracts.hs`](examples/DriverContracts.hs) for a complete example guarding [`examples/driver.h`](examples/driver.h):

```haskell
-- @header driver.h
module DriverContracts where

-- Every hook receives `real` (the underlying C implementation) as its first argument:
wrap_dev_write :: (CInt -> CUInt -> CInt -> IO CInt) -> CInt -> CUInt -> CInt -> IO CInt
wrap_dev_write real h sector val = do
  handles <- readTVarIO world
  case M.lookup h handles of
    Nothing -> violation "unknown handle" >> return (-1)
    Just info -> case lifecycle info of
      Closed          -> violation "use-after-close" >> return (-1)
      Unauthenticated -> violation "write before auth" >> return (-1)
      Authenticated Engineer | sector < 0x1000 ->
        violation "Engineer cannot write bootloader sector" >> return (-1)
      Authenticated _ ->
        real h sector val -- Contract satisfied: call into C!
```

### 3. Run in either mode

#### Mode A: Compiler wrapper (`contractor cc` / `contractor gcc`)
Intercepts static `.c` / `.o` calls at link time using `-Wl,--wrap`:

```bash
./contractor cc examples/DriverContracts.hs examples/app.c examples/driver.c -o examples/app_checked
./examples/app_checked
```

Compile-only steps (`-c`, `-S`, `-E`) pass straight through to the C compiler, so multi-step Makefiles work out of the box:

```makefile
CC = ./contractor cc examples/DriverContracts.hs
```

#### Mode B: Zero-recompile `LD_PRELOAD` (`contractor run`)
Intercepts shared-library calls on an **already-compiled** dynamically linked binary without recompiling the C source:

```bash
gcc -shared -fPIC examples/driver.c -o examples/libdriver.so
gcc examples/app.c -Lexamples -ldriver -Wl,-rpath,./examples -o examples/app_plain

./contractor run examples/DriverContracts.hs -- ./examples/app_plain
```

### Example Output (`lash test`)

```text
1. Opening flash0...
  [C driver] opened 'flash0' -> handle 1

2. Attempting write BEFORE authentication:
  [CONTRACT VIOLATION] dev_write before dev_auth on handle 1 (flash0)
   -> returned -1

3. Authenticating as Engineer and writing user sector 0x2000:
  [C driver] handle 1 authenticated with token 1
  [C driver] FLASH WRITE handle=1 sector=0x2000 val=42
   -> returned 0

4. Engineer attempting write to protected bootloader sector 0x0040:
  [CONTRACT VIOLATION] Engineer cannot write bootloader sector < 0x1000 (got 64)
   -> returned -1

5. Escalating to Lead and writing bootloader sector 0x0040:
  [C driver] handle 1 authenticated with token 2
  [C driver] FLASH WRITE handle=1 sector=0x0040 val=99
   -> returned 0

6. Closing flash0, then attempting use-after-close write:
  [C driver] closed handle 1
  [CONTRACT VIOLATION] use-after-close on handle 1 (flash0)
   -> returned -1

7. Opening flash1 and forgetting to close it before exit:
  [C driver] opened 'flash1' -> handle 2
  [C driver] handle 2 authenticated with token 1

main() returning normally...
  [CONTRACT VIOLATION] Resource leak at exit: handle 2 ('flash1') left in state Authenticated Engineer
```

---

## CLI Reference

```text
contractor init  <header.h> [-o Contracts.hs] [--force]
    Scaffold a typed Haskell contract module from a C header or source file.

contractor cc    <Contracts.hs> [--header <header.h>] [--] <gcc-args...>
    Compile & link C code with linker-level symbol wrapping (-Wl,--wrap).
    (Alias: `contractor gcc ...`)

contractor run   <Contracts.hs> [--header <header.h>] [--] <program> [args...]
    Build the contract library and run an existing dynamically-linked C binary
    under LD_PRELOAD without recompiling the C code.

contractor build <Contracts.hs> [--header <header.h>] [-o libcontractor.so]
    Compile a standalone dual-mode contract shared library (.so).
```

### Environment Variables
- `CONTRACTOR_GHC` — Override path to `ghc` (otherwise discovered from `PATH`, `~/.nix-profile/bin/ghc`, or `~/.ghcup/bin/ghc`).
- `CONTRACTOR_CC` — Override the C compiler invoked by `contractor cc` (defaults to GHC's ABI-matched `"C compiler command"` from `ghc --info`).

---

## Contract Module Conventions & Supported C Types

- **Header binding:** Add `-- @header path/to/header.h` at the top of your `.hs` file (generated automatically by `contractor init`), or pass `--header <file.h>` on the CLI.
- **Function hooks:** Define `wrap_<c_func_name>` taking the real C function as its first argument. Only functions with a top-level `wrap_<name>` definition are wrapped.
- **Exit hook:** Optionally define `onExit :: IO ()` to verify final state invariants (e.g., all handles closed, all transactions committed) when the C process exits.

| C Type | Haskell FFI Type |
| :--- | :--- |
| `void` *(return)* | `IO ()` |
| `int`, `unsigned int` | `CInt`, `CUInt` |
| `short`, `unsigned short` | `CShort`, `CUShort` |
| `long`, `unsigned long` | `CLong`, `CULong` |
| `long long`, `unsigned long long` | `CLLong`, `CULLong` |
| `char`, `signed char`, `unsigned char` | `CChar`, `CSChar`, `CUChar` |
| `float`, `double` | `CFloat`, `CDouble` |
| `bool`, `_Bool` | `CBool` |
| `size_t`, `ssize_t`, `ptrdiff_t`, `intptr_t`, `uintptr_t` | `CSize`, `CSsize`, `CPtrdiff`, `CIntPtr`, `CUIntPtr` |
| `int8_t` .. `int64_t` | `Int8` .. `Int64` |
| `uint8_t` .. `uint64_t` | `Word8` .. `Word64` |
| `enum <name>` | `CInt` |
| `char *`, `const char *` | `CString` |
| Any other pointer (`void *`, `struct T *`, `T **`, etc.) | `Ptr ()` |

*(Variadic `...` functions and `static`/`inline` internal-linkage helpers are skipped automatically.)*

---

## Repository Layout

- [`app/Main.hs`](app/Main.hs) — CLI entrypoint (`init`, `cc`/`gcc`, `run`, `build`)
- [`src/Contractor/Types.hs`](src/Contractor/Types.hs) — C/Haskell FFI signature types
- [`src/Contractor/CParser.hs`](src/Contractor/CParser.hs) — Dependency-free C header & source declaration parser
- [`src/Contractor/Codegen.hs`](src/Contractor/Codegen.hs) — Contract template, Haskell FFI shim, and dual-mode C bridge generators
- [`src/Contractor/Toolchain.hs`](src/Contractor/Toolchain.hs) — Dynamic GHC/RTS toolchain discovery, `.so` builder, linker wrapper, and ELF `LD_PRELOAD` runner
- [`examples/`](examples/) — End-to-end stateful flash driver contract demo

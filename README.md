# olmecs

A fast, generic entity-component-system for GHC ≥ 9.14.

*olmecs* — **Olmec** + **ECS**. The name is short enough to type and specific
enough not to collide with another ECS package.

olmecs is a from-scratch ECS that keeps none of apecs' legacy API. There is no
Template Haskell, no `Component` class, no `Storage` associated type family, and
no `makeWorld`. A world is a list of component types; a component is any unboxed
type the world has a store for, found by type at compile time.

## Performance

**Benchmarks do not live in this repository.** They all live in
[`../ecs-benchmark`](../ecs-benchmark), which owns the cross-framework table.
Every olmecs scenario there goes through the core API and nothing else:
`newWorld`, `spawn`, `insertC`, `cmap`, `cfold`, `getC`, `despawn`. No scenario
imports `Olmecs.Simd*`, `Olmecs.Arch*`, `Olmecs.BroadPhase`, `Olmecs.Store`,
`Olmecs.Component` or `Olmecs.Focus`. Those modules exist, but a benchmark that
needs one of them is measuring an engine, not the product, and does not belong
in this table.

All figures: one x86-64 machine, GHC 9.14.1 `-O2`, process pinned to one core,
best of 5–8 runs, load < 1.5. The full multi-framework table and methodology are
in `../ecs-benchmark/results/RESULTS.md`. The olmecs column was re-collected on
2026-12-07 after the index-threading change described below.

| scenario | olmecs | hecs 0.11 | apecs 0.10.1 | olmecs / hecs |
|---|---|---|---|---|
| `sparse-1` | 0.672 | **0.661** | 9.472 | 1.02x slower |
| `sparse-10` | 0.574 | **0.477** | 7.249 | 1.20x slower |
| `sparse-50` | 0.558 | **0.523** | 7.622 | 1.07x slower |
| `sparse-90` | 0.556 | **0.526** | 7.694 | 1.06x slower |
| `sparse-100` | 0.555 | **0.525** | 7.594 | 1.06x slower |
| `shapes-f32x2` | 0.687 | **0.483** | 6.787 | 1.42x slower |
| `shapes-f32x4` | 1.243 | **1.022** | 8.615 | 1.22x slower |
| `shapes-f32x8` | 2.593 | **1.240** | 9.606 | 2.09x slower |
| `three-components` | 0.780 | **0.602** | 7.959 | 1.30x slower |
| `multi-query` | 0.612 | **0.512** | 6.014 | 1.19x slower |
| `structural` | 19.965 | 49.362 | — | 2.5x faster |
| `spawn` | 64.302 | 43.663 | **27.032** | 1.47x slower |
| `bulk-spawn` | 33.660 | **23.792** | — | 1.4x slower |
| `random-write` | 16.339 | **14.547** | 4.546 | 1.12x slower |
| `fragmentation` | **0.517** | 1.057 | 6.039 | 2.0x faster |
| `random-access` | **10.718** | 14.142 | 1.792 | 1.3x faster |
| `lifecycle` | **27.040** | 32.516 | 29.540 | 1.2x faster |
| `many-archetypes` | 0.453 | 0.497 | 4.182 | 1.1x faster |
| `scale-1K…64M` | 0.654–0.797 | 0.516–0.903 | 7.3–8.2 (to 1 M) | 1.0–1.3x slower |

The 16 iteration rows are one collection window. `spawn`/`bulk-spawn` are
build-only, are not in the geometric mean, and were re-measured slightly later
on the same day after `spawnMany` was added.

The 16 iteration scenarios' geometric mean is **1.583 ns/visited**: hecs is
1.579, so the columns are within 0.3% of each other on that aggregate. Before
the 2026-12-07 round the same table put olmecs at 2.155.

What the numbers say:

- **Bulk iteration is now within 1.02–2.09x of hecs**, down from 1.4–2.7x.
  The `sparse-*` joins are effectively tied; the remaining gap is concentrated
  in `shapes-f32x8` (2.09x), where hecs' loop is auto-vectorised and `cmap` is
  still a scalar read/add/write per field. That is a SIMD-in-the-core-API
  question, not an address-arithmetic one.
- **`fragmentation` and `lifecycle` are first.** `fragmentation` is 0.517
  against legion 0.879 and hecs 1.057: one store per component means 100
  archetypes of 50 entities cost the same loop as one archetype of 5000.
  `lifecycle` is 27.040 against legion 27.108 and EnTT 28.009 — a 0.3% margin
  over legion that should not be read as a win; it is spawn-dominated (the
  allocator plus one insert per component is most of a cycle).
- **`three-components` is second** (0.780; hecs 0.602), ahead of legion 0.813,
  bevy 1.392 and flecs 1.397. The group layer's prepared readers go through the
  same two-unit flat accessors as the fused joins.
- **`random-access` is third** (10.718). A sparse set stores
  `entity -> slot` directly, so a lookup is two dependent loads; tuned apecs
  (1.792) stores the component in a direct-indexed cache and EnTT's dense pools
  come in at 6.040. hecs needs `entity -> archetype -> offset` and is slower
  (14.142).
- **`random-write` is a near-tie with hecs** (16.339 vs 14.547) and behind
  apecs (4.546). A write is `getC` followed by `insertC` of the modified value
  — there is no mutable component reference, so it copies out and back.
- **`spawn` is not olmecs' axis.** 64.302 ns/entity against apecs 27.032,
  EnTT 31.443, hecs 43.663. The allocator plus a store insert per component is
  the honest cost of the per-entity constructor; the batch form (`spawnMany`,
  `bulk-spawn` 33.660) is described below.
- **`many-archetypes` is 0.453**, behind shipyard's 0.226 and ahead of hecs
  (0.497) and EnTT (0.491): the row is one dense `cmap` over a single component,
  so archetype count cannot change the path.
- **Scaling is flat**: 0.654 ns at 1 K to 0.797 at 64 M (1.22x), and level with
  hecs at the two largest sizes.
- **apecs is tuned, not raw.** Its column uses apecs' own `UCache`/`SCache`
  stores with a capacity sized to the scenario's component count, instead of the
  default `Map`. See `../ecs-benchmark/results/RESULTS.md` §0.6.

### The 2026-12-07 round: threading the index through the representation

`Flat` used to take a byte offset and convert it per field
(`(i * stride + off) >> 2`). GHC's native code generator does not
strength-reduce that chain, so a two-float join spent roughly two dozen
instructions per entity on address arithmetic for four loads and four stores.
The accessors now carry both units at once — `(bytes/4, bytes)` — and the hot
loops (`mapInPlace`, `forEachJoin`, `foldComponents`, the group prepared
readers) advance a running index instead of multiplying per row. The API did
not change and no benchmark workload changed; all twelve test suites pass.

| row | before | after |
|---|---|---|
| `sparse-1` | 1.083 | 0.672 |
| `sparse-100` | 0.911 | 0.555 |
| `shapes-f32x2/4/8` | 0.903 / 1.724 / 3.315 | 0.687 / 1.243 / 2.593 |
| `three-components` | 1.267 | 0.780 |
| `multi-query` | 0.720 | 0.612 |
| `fragmentation` | 0.970 | 0.517 |
| `many-archetypes` | 0.618 | 0.453 |
| `scale-1K…64M` | 0.985–1.067 | 0.654–0.797 |

The per-entity `IORef` paths (`structural`, `random-access`, `random-write`,
`lifecycle`, `spawn`) do not go through these loops and are unchanged within
noise. Details, including the A/B protocol and the one deliberately different
choice for the group layer, are in `../ecs-benchmark/results/RESULTS.md` §0.2f.

### Parallel iteration

`cmapPar` is the parallel form of `cmap` (not of `cmapM`; effectful bodies are
not parallelized automatically). It splits the same fused loops into contiguous
ranges and runs them on the RTS capabilities:

```haskell
runSystem (cmapPar (\(Velocity vx vy, Position px py) ->
                     Position (px + vx) (py + vy))) w

runSystem (cmapParWith 4 (sameBody)) w   -- explicit worker count
```

It requires `-threaded` and `+RTS -N`; without them every call is serial. The
world must not be mutated concurrently (`insertC`/`deleteC`/`despawn` from
another thread), and the body must be pure — an exception from any chunk is
caught and rethrown on the calling thread after the other chunks finish.

Workers are persistent: the first call creates them, later calls only pay one
`MVar` put and take per chunk. The calling thread runs one chunk itself, so `k`
chunks use `k - 1` worker threads and the calling capability. That removed the
fork-per-call cost, which dominated the 100 K case and was still visible at 1 M.

Measured on 8 capabilities (`taskset -c 0-7`, `+RTS -N8`), the same
protocol as the cross-framework parallel table in
`../ecs-benchmark/results/parallel.txt`:

| entities | serial | `cmapParWith 8` | speedup |
|---|---|---|---|
| 100 K | 0.067 ms | 0.041 ms | **1.67x** |
| 1 M | 0.679 ms | 0.190 ms | **3.58x** |
| 4 M | 3.095 ms | 1.491 ms | **2.08x** |

The 1 M number is the best case: the loop is compute-bound. At 4 M it is
memory-bandwidth-bound, so adding cores stops helping. That shape is why the
cross-framework table shows three entity counts; an earlier run at 12
capabilities reached ~5.1x at 1 M, and the 8-worker numbers above are not
comparable to it (thread count is a measurement variable). These rows were
re-measured on 2026-12-07 together with the serial loop: serial got ~1.36x
faster while the parallel pass stayed within a few percent, so the *ratio*
fell at 100 K and 4 M. Absolute parallel times are in
`../ecs-benchmark/results/parallel.txt`.

Only the two fused shapes (`c -> c` and the two-component joins) get a
range-split fast path. `Entity` groups and tuple-result groups go through the
generic group loop, still parallel, but their aligned path prepares the store
arrays once per query instead of once per row. A three-component join at 1 M is
~1.15 ns/entity serial and ~0.37 ns/entity at 12 capabilities; it used to be
~7 ns because every row re-read each store pointer and re-checked alignment.
The paired (non-aligned) path still looks each component up per row.

### What is not measured here

The package also contains experimental storage engines (`Olmecs.Simd`,
`Olmecs.SimdArch`, `Olmecs.SimdLanes`, `Olmecs.Arch`, `Olmecs.ArchWorld`,
`Olmecs.BroadPhase`). They are separate modules, not re-exported by
`Olmecs`. The cross-framework suite does not benchmark them, and this repository
no longer carries benchmark code for them. Earlier
README revisions quoted their microbenchmarks as if they were the core API; that
was the mistake this section exists to avoid. If you use one of those modules
directly, measure your own workload.

## Design

> **Scope.** The design notes below include the experimental SIMD/archetype
> engines. They are not part of the core API, their benchmarks have been
> removed, and their numbers must not be quoted as this library's performance.
> The core-API table above is the product.

There are two storage engines. Both are complete and tested; they differ in
what a query must do to find an entity's component.

### Archetype storage

An archetype is a record of aligned parallel arrays — one `Arch` per component —
whose entries are always in the same order:

```haskell
data Unit   = Unit   (Arch Position) (Arch Velocity)  -- entities with both
data Static = Static (Arch Position)                  -- entities with Position only

data World = World Unit Static
```

A query that matches one archetype is a single aligned loop: read array `i`,
write array `i`. No index lookup, no indirection, no branching.

```haskell
step :: World -> IO ()
step w = eachJoinArch (wUnit w) $ \(Velocity v) (Position p) -> Position (p + v)
```

The trade-off: an entity's components must share an archetype, so adding or
removing a component moves the entity between archetypes. That cost lands on
spawn/despawn rather than on iteration, which is the right trade for a game —
they iterate far more than they restructure.

**Invariant.** Every array in a multi-component archetype must be pushed, grown
and *removed* together. Use `spawnIn2` and `removeFrom2`; using the
single-component `removeFrom` on a multi-component archetype breaks alignment.
The test suite checks this.

### Sparse-set storage

The other engine keeps one sparse set per component:

```
sparse  :: IOVector Int   -- entity id -> dense slot, or -1
denseE  :: IOVector Int   -- dense slot -> entity id
denseV  :: IOVector a     -- dense slot -> component
```

This allows independent component lifetimes at arbitrary density: any entity can
have or lack any component, in any combination, without moving between
archetypes. The cost is that a two-component query must translate an entity id
to a slot, and that indirection is worth about 0.5 ns per entity (1.25 vs 1.74).

Use the sparse set when you need unrestricted component composition; use
archetypes when you have a few recurring component combinations and want maximum
iteration speed.

### Scalar vs SIMD: the full 2×2

The same loop everywhere — 1000 entities, `position += velocity`, two `f32`
fields, two adds. CPU-pinned, best of 6–8 runs.

| | **scalar code** | **SIMD code** |
|---|---|---|
| **GHC 9.14 (NCG)** | 0.927 | **0.168** (hand-written primops) |
| **rustc 1.99 (LLVM)** | 0.495 | 0.138 (auto-vectorised) |

Read it in three parts:

1. **rustc beats GHC without SIMD** (0.495 vs 0.927, 1.87×). Cause: GHC's
   native code generator does not unroll loops; LLVM unrolls 2×, which puts
   twice as many independent memory accesses in flight. Hand-unrolling in GHC
   recovers most of it (0.556, i.e. 1.12×) but not all, because the remaining
   cost is addressing-mode selection.

2. **rustc also beats GHC with SIMD** (0.138 vs 0.168), because LLVM
   auto-vectorises to 4-wide `addps` over eight entities per iteration, while
   the GHC kernel here moves two entities per 128-bit `addps`. GHC cannot
   auto-vectorise at all — the details below — so this width is what you get by
   hand.

3. **But GHC's SIMD beats hecs' scalar query** (0.168 vs 0.481). This is the
   comparison that matters for an ECS library: hecs' iterator abstraction
   prevents its compiler from vectorising, so it pays 6 scalar instructions per
   entity while a hand-vectorised archetype pays 4 for two.

Two earlier claims in this section were wrong and are corrected above: that
hecs was SIMD (it is not — two `addss`, verified by disassembly), and that GHC's
*scalar* code was faster than rustc's (it was GHC scalar compared against rustc
*vectorised*. At equal vectorisation rustc wins, 0.495 to 0.927.)

One sub-result worth keeping: splitting a loop into two passes over the array
("all x lanes, then all y lanes") costs 1.73×, because each pass streams the
same cache lines again. Interleaving the two lanes in one loop is correct.

### Platform support: what runs where

The SIMD storages (`Olmecs.SimdArch`, `Olmecs.Simd`) are **x86-only**. That
is a real constraint, so here is exactly what it means and what the risk
actually is.

**The instructions emitted are plain SSE2 and nothing else.** Disassembling the
library's own output gives:

```
addps  × 1
movups × 3
```

No `vaddps`, no `ymm`, no `vzeroupper`. Verified by compiling `Olmecs.SimdArch`
with `-S` and grepping the result.

**This means two fears are unfounded:**

- *"What if the CPU has no SSE2?"* — impossible on x86-64. SSE2 is mandated by
  the System V AMD64 ABI; a 64-bit x86 machine that could not execute SSE2 could
  not run its own operating system. GHC's x86-64 backend assumes SSE2 as a
  baseline and exposes no `-march` / `-msse` flag to lower or raise that.
- *"What about a CPU that only has AVX2?"* — no such CPU. AVX2 is a superset of
  SSE2; anything with AVX2 has SSE2.

**The real constraint is the opposite direction: architecture, not CPU
features.** The `FloatX4#` / `DoubleX2#` primops are lowered by GHC's *x86*
native code generator. On aarch64 the equivalent operations exist but under
different primop names and widths (NEON), so this code does not compile there.
A CPP guard turns that into one readable message:

```
error: "Olmecs.SimdArch requires an x86-64 target: it uses the FloatX4#
        primops, which only GHC's x86 native code generator lowers to
        instructions. Use Olmecs.Arch (scalar, portable) or Olmecs.Soa
        instead."
```

**Portable alternatives, and their cost:**

| storage | portable | entity-matched | ns/visited (x86) |
|---|---|---|---|
| `Olmecs.SimdArch.joinSimd` | ❌ x86 only | ✅ | **0.168** |
| `Olmecs.Simd.join2` | ❌ x86 only | ❌ index-aligned | 0.131 |
| `Olmecs.Soa.joinSoa` | ✅ | ❌ index-aligned | 0.927 |
| `Olmecs.Arch.forEachPair` | ✅ | ✅ | 1.726 |
| `Olmecs.Store.forEachJoin` | ✅ | ✅ | 2.41 |

On ARM today you would use `Olmecs.Arch.forEachPair`: entity-matched and
portable, but 2.9× slower than hecs rather than 3.1× faster. If ARM support
matters, the work is to add a NEON backend behind the same `Arch2` interface —
the hot loop is ~30 lines, so this is a bounded piece of work, not a rewrite.

**What is *not* at risk:** everything else in the library. `Store`, `Arch`,
`Soa`, `Entity`, `Focus`, `System` use no vector primops and compile anywhere
GHC 9.14 runs.
### SIMD on GHC's own codegen, no LLVM

GHC 9.12's **native code generator** emits real SIMD. The `FloatX4#` family in
which compiles to exactly the loop you would write by hand:

```asm
movups (%rbx,%rdx,4),%xmm0     -- velocity, four entities
movups (%rax,%rdx,4),%xmm1     -- position, four entities
addps  %xmm0,%xmm1             -- four entities, one instruction
movups %xmm1,(%rax,%rdx,4)
addq   $4,%rdx
```

#### The 2.3× that comes from addressing, not instructions

The first working version of this kernel also used `addps`, and ran at 0.314.
The final one runs at 0.131 — **same instruction, ~2.4× faster**. The difference
is entirely how the address is formed:

```asm
-- 0.314: GHC rebuilds the address on every access
movq   %rdx,%rsi
shlq   $2,%rsi
movups (%rbx,%rsi,4),%xmm0

-- 0.131: the loop counter IS the offset; the address is the addressing mode
movups (%rbx,%rdx,4),%xmm0
addq   $4,%rdx
```

Keep the loop counter as an `Int#` measured in the primops' own offset unit
(floats), advancing by 4 per vector, instead of a vector index GHC has to shift
on every access. If you write SIMD kernels on GHC, get this right first.

#### Measuring this is treacherous

The same source, as the only vector kernel in its binary, runs at 0.131. Built
with a second, *never-called* SIMD kernel elsewhere in the binary, it runs at
0.252. Loop alignment interacts with the instruction cache. **One vector kernel
per benchmark binary**, or the number means nothing.

Three things I got wrong on the way here, recorded so they are not repeated:

1. **I claimed "GHC NCG has no SIMD, so hecs' edge is unreachable."** Wrong.
   Always check `-ddump-asm` before concluding a codegen can't do something.
2. **The primops' index counts vectors/offsets, not bytes.** Passing `i * 16`
   segfaults rather than miscomputing — at least a loud failure.
3. **`MutableByteArray#` cannot cross a lifted function boundary.** It can,
   inside a `data` wrapper — that discovery is what made "Olmecs.Simd"
   possible at all. The arrays live in a `data Simd2`, and the loops run inside
   a single `IO` action with explicit `State#` threading.

### `Olmecs.Simd`: the vectorised storage is in the library

The SIMD kernel from the previous section is now a usable module, not a
benchmark. `Olmecs.Simd` exports `Simd2` — two parallel, 16-byte-aligned
float arrays — plus element access, copy, fill, and the vectorised join:

```haskell
import Olmecs.Simd

p <- newSimd2 1000        -- 1000 (x, y) pairs, zero-filled
v <- newSimd2 1000
setSimd2 v (1, 1)
replicateM_ 2000 (join2 p v)    -- p += v, four entities per addps

-- verified: after 2000 joins every element is exactly 2000.0
```

Measured through the public API (an earlier standalone probe, one vector loop in the
binary, best of 8 runs):

| implementation | ns/visited | contract |
|---|---|---|
| **`Simd.join2`** | **0.131** | index-aligned |
| `SimdArch.joinSimd` | 0.168 | entity-matched |
| hecs 0.11 query | 0.481 | entity-matched |
| scalar GHC loop, same work | 0.927 | index-aligned |

`join2` and `joinSimd` are 3.9× and 3.1× faster than hecs respectively. The
honest comparison is the `joinSimd` row: `join2` does less — it assumes the two
arrays are already in matching order, so there is no entity lookup to do.

`join2` handles any element count: the body runs `floor(n/4)` vectors, and a
scalar tail covers the remainder. This is tested for every count 0–12, because
the first version got it wrong — the scalar pass started at index 0 instead of
after the vector body, so the first four elements were updated twice. That bug
was caught by the test, not by review.

The storage is deliberately opaque: `Simd2` exposes only its capacity, so a
caller cannot desynchronise the two lane arrays.

#### Generalising over width and element type

`Simd2` is the fast path for two `Float` lanes. The same machinery is also
exposed generically, selected by a phantom tag:

```haskell
addLane  (Proxy :: Proxy V4F) n dstAddr srcAddr   -- four Float per addps
addLane  (Proxy :: Proxy V2D) n dstAddr srcAddr   -- two Double per addpd

-- or with owned storage and no addresses:
a <- newSimdLaneArray 1000 4        -- 4-byte elements
fillSimdLane (Proxy :: Proxy V4F) a 1000 1.0
joinLane (Proxy :: Proxy V4F) 1000 dst src
```

The tag is a phantom type, not the unboxed vector type, because unlifted types
cannot be class parameters. Each `SimdLane` instance contains its own vector
load/add/store, so the whole loop specialises to one flat primop loop.

**The abstraction is zero-cost.** Measured three ways on the same workload, one
variant per process:

| layer | ns/visited |
|---|---|
| hand-written primop kernel (earlier probe) | 0.235 |
| library `join2` (earlier probe) | 0.131 |

That is the whole point: you pay nothing for the general interface.

#### What the NCG will *not* vectorise

Integer vectors are absent from this module on purpose. GHC 9.12's native code
generator rejects them outright:

```
$ ghc -O2 -S Probe.hs
ghc-9.12.3: sorry! (unimplemented feature or known bug)
  Unsupported vector instruction for the native code generator:
MO_V_Add 4 W32
Please use -fllvm.
```

`FloatX4#` and `DoubleX2#` work; `Int32X4#`, `Int64X2#`, `Word32X4#` do not
without LLVM. 256-bit `FloatX8#` needs `-mavx2` and is likewise unavailable by
default. So a no-LLVM SIMD library on GHC 9.12 is float-only and 128-bit-only —
worth stating plainly rather than discovering at link time.

Two more bugs were caught by the tests while adding this: `joinLane` had no
scalar tail (so any count not a multiple of the vector width silently dropped
the remainder), and `fillSimdLane` vector-stepped past its bound and overwrote
elements beyond `n`. Both now have explicit tests, including every count 1–9.

`GHC.Exts` (`plusFloatX4#`, `readFloatOffAddrAsFloatX4#`,
`writeFloatOffAddrAsFloatX4#`, `broadcastFloatX4#`) lowers to `addps`/`movups`
with no LLVM backend, no C and no FFI.

An earlier `SimdBench` probe packed two entities into one 128-bit vector:

```haskell
-- pos vector = [ e0.x, e0.y, e1.x, e1.y ]
-- vel vector = [ e0.dx, e0.dy, e1.dx, e1.dy ]
plusFloatX4# pv vv      -- one instruction updates both entities
```

which compiles to exactly the loop you would write by hand:

```asm
movups (%rbx,%rdx,4),%xmm0     -- velocity of two entities
movups (%rax,%rdx,4),%xmm1     -- position of two entities
addps  %xmm0,%xmm1             -- both entities, one instruction
movups %xmm1,(%rax,%rdx,4)     -- store both back
addq   $4,%rdx
```

### SoA storage, derived: `Olmecs.Soa`

Component *layout* is the second-biggest lever on this workload, after SIMD. The
library can derive it for you. Write the component exactly as you normally
would:

```haskell
data Position = Position !Float !Float deriving (Generic)
data Velocity = Velocity !Float !Float deriving (Generic)

p <- newSoa 1024 :: IO (SoaArch Position)   -- one IOVector Float per field
v <- newSoa 1024 :: IO (SoaArch Velocity)
joinSoa v p $ \(Velocity vx vy) (Position px py) -> Position (px + vx) (py + vy)
```

`SoaArch` stores one vector per *field*, split from `Rep Position` by the
`GFields` class, instead of one interleaved array of `Position`. Nothing about
the component type changes and no TH is involved.

**The abstraction is free.** GHC specialises the whole `Generic` chain away, and
the emitted loop is scalar array code with no dictionary call, no reification
and no allocation:

```asm
movss  (%rsi,%r9,4),%xmm0      -- velocity.x
movss  (%r14,%r9,4),%xmm1      -- position.x
addss  %xmm0,%xmm1
movss  %xmm1,(%r14,%r9,4)      -- position.x := ...
```

**`joinSoa` is index-aligned, not entity-matched.** It requires both stores to
have been pushed in the same order — that is archetype-style semantics, and it
is the same contract as `Simd.join2`. It is *not* comparable to an archetype or
sparse-set query, which find entities by component set.

Measured with an earlier `layout` probe, same data, CPU-pinned, one variant per process:

| layout | ns/visited |
|---|---|
| SoA (`SoaArch`, four `Arch Float` lanes) | **1.262** |
| AoS (`Position !Float !Float`, interleaved) | 1.481 |

So the SoA split is worth ~15% over interleaved records. For the much larger
gains, use SIMD: `SimdArch.joinSimd` reaches 0.168 and `Simd.join2` 0.131.

Two cautions about measurement, both learned the hard way:

- **Measure one variant per process.** Putting two copies of this loop in one
  binary moves both from 0.61 to 0.93 — code-placement effects, not real cost.
- **Pin the CPU.** Background load on another core took the same binary from
  0.50 to 3.0 ns/visited.

### What the engine costs, and what C says about it

The scalar archetype (`Arch.forEachPair`) sits at 1.726 ns/visited against
hecs' 0.481. That gap is **not** the abstraction — `forEachPair` measures the
same as a hand-written loop over the same arrays, to within noise. It is code
generation and layout, as the 2×2 table above shows.

For calibration, the identical loop in C, CPU-pinned, scalar (no
auto-vectorisation):

| implementation | ns/visited |
|---|---|
| C `-O2 -fno-tree-vectorize`, SoA | 0.496–0.519 |
| C `-O2 -fno-tree-vectorize`, AoS | 0.498 |
| rustc `-O` forced scalar | 0.495 |
| **GHC 9.14 NCG scalar, SoA** | **0.927** |

So scalar C, scalar Rust and scalar GHC are 0.50, 0.50 and 0.93. **The 1.85×
gap is GHC's**, and the cause is the missing unroll pass, not the language: the
same GHC scalar loop hand-unrolled 2× measures 0.556 (see the section above).

Two optimisations that were tried and **rejected**, so they are not repeated:

- **Four-fold unroll of `forEachPair`.** As a standalone loop over `IOVector` it
  is faster, but inside the library — where the update function arrives through
  a dictionary and the component type is opaque — it measured 6% *slower*
  (1.53 vs 1.45 on an older build). The comment on `forEachPair` records this.
  Note the distinction: unrolling helps a *specialised* loop (that is what the
  0.927 → 0.556 measurement above is) but not a dictionary-dispatched one.
- **Two-pass sparse join** (materialise slots, then walk). Slower than the
  single pass inside the module; see the sparse section below.
### Why the sparse set costs more, measured

Same components (2 × `Float`), same world (10000 entities, 1000 with both),
same 2-add body, CPU-pinned, one variant per process:

| how the 1000 matched entities are walked | ns/visited |
|---|---|
| archetype `forEachPair` | 1.726 |
| sparse `forEachJoin` | 2.41 |

The sparse join costs about 1.8 ns more. That is the sparse probe's dependent
load: the address of the component array read is not known until the sparse
array returns, so the CPU cannot prefetch it. The archetype form has no such
chain.

For reference, the two layouts inside the archetype engine, same data
(earlier `layout` probe, CPU-pinned):

| layout | ns/visited |
|---|---|
| AoS (`Position !Float !Float`, two-field records) | 1.481 |
| SoA (four `Arch Float`, one array per lane) | 1.262 |

So layout is worth ~15% and the sparse probe is worth ~2×. That ordering is why
the archetype engine is the default and the sparse set exists for the cases an
archetype cannot express (a world whose component sets change often).

The two-pass alternative was implemented and measured, because an earlier
haddock claimed it helped and then an earlier correction claimed it hurt. Both
claims were wrong about *why*:

| variant | raw arrays | inside `Olmecs.Store` |
|---|---|---|
| single pass | 1.89 | **2.24** |
| two passes (scratch slot array) | **1.72** | 2.47 |

Two passes really are ~9% faster on raw arrays — materialising the slots does
break the probe→load dependency. But inside the module the same algorithm is
~10% *slower*, because the scratch array must be grown, re-read and
bounds-checked on every call, which costs more than the chain it removes at this
size. The library keeps the single pass.

(Those four numbers are from an older build and are relative, not comparable to
the pinned figures in the tables above; they are kept because the *direction* is
the point. Re-measure before changing the implementation.)

The lesson generalises: **a standalone copy of an algorithm is not a valid proxy
for its cost once it is embedded behind a module's indirection.** Measure the
real call site.
## Quick start

The archetype engine, which is the fast path. Note that it is the one API here
that still takes the allocator explicitly: an archetype unit is a plain record of
archives with no `Generic`-derived store lookup, so there is no world to own the
allocator and no typed field to find it through. The sparse-set engine below has
no such argument, because its world is a `Generic` record.

```haskell
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeApplications #-}

data Unit = Unit (Arch Position) (Arch Velocity) deriving (Generic)
data World = World Unit

main :: IO ()
main = do
  p <- newArch 16384 16384
  v <- newArch 16384 16384
  let u = Unit p v
  alloc <- newEntityAllocator 16384

  -- spawn 1000 entities into the archetype
  replicateM_ 1000 $ spawnIn2 alloc u (Position 0) (Velocity 1)

  -- one aligned loop over the archetype
  eachJoinArch u $ \(Velocity vv) (Position pp) -> Position (pp + vv)

  ps <- components p
  print (U.toList ps)
```

The sparse-set engine, when you need unrestricted component composition:

```haskell
import Olmecs
import Control.Monad.IO.Class (liftIO)

-- The world is a list of component types. That is the whole declaration: no
-- store fields to write, no allocator field to remember.
type GameWorld = World '[Position, Velocity]

-- A system is ReaderT GameWorld IO, so it composes with ordinary do-notation.
step :: System GameWorld ()
step = do
  e <- spawn (Position 0 0, Velocity 1 1)
  cmap (\(Velocity vx vy, Position px py) -> Position (px + vx) (py + vy))
  Position x y <- getC e
  liftIO (print (x, y))

main :: IO ()
main = do
  w <- newWorld @GameWorld 65536 64  -- builds the stores and the allocator
  runSystem step w
```

Why a list rather than a record of stores? The record was not wrong, but every
field in it was mechanical: each one restated the same `SparseSet` wrapper, and
the allocator was an unrelated field that had to sit in exactly one place.
Listing the components is the only part that carries information.

It also removes two failure modes the record had. Naming the same component
twice is now a compile error (`world has 2 stores for component 'Position'`)
rather than a second store whose writes the reads never see, and forgetting the
allocator is not possible at all, because `newWorld` always builds it.


### Batch construction: `spawnMany`

`spawn` is the per-entity constructor. When a level load or a prefab needs
thousands of entities at once, `spawnMany` takes a list of values (a component
or a tuple of up to nine) and allocates plus inserts them in one pass:

```haskell
es <- spawnMany
        [ (Position (fromIntegral i) 0, Velocity 1 0.5)
        | i <- [0 .. 9999] ] :: System GameWorld [Entity]
```

It is not a loop over `spawn`. Each component is written with the store's
`insertMany`, which grows the store once and then writes every element with
the arrays already in hand, so the per-entity `IORef` reads of the
single-entity path disappear. The returned ids line up with the input list.

Measured in the cross-framework `bulk-spawn` row (same world, same 10 000
entities, `spawnMany` vs `spawn`): **33.660 vs 64.302 ns/entity**, 1.9x. For
comparison hecs `spawn_batch` is 23.792 and shipyard `bulk_add_entity` 21.282;
both rows are build-only and are excluded from the geometric mean.

A note on the implementation: `insertMany` needs `{-# INLINE #-}`. It is a
`FlatComp`-polymorphic function, and without the pragma the dictionary is never
specialised at the call site: the same batch measured **290 ns/entity instead
of 26** in an isolated probe. The pragma is the whole difference, and it was
missing because the function had no benchmark until this row existed.

`runSystem` appears once, at the boundary between the game and `main`. That is
the whole point of the type: a system can call another system, loop with
`replicateM_`, or run over a list with `mapM_`, and none of that needs the world
passed back in.

`cmap` is the pure iterator, `cmapM` the effectful one, and neither needs a type
application here. The shape of the group picks the traversal, and the
constructors fix the components:

```haskell
cmap  (\(Position x y) -> Position (x + 1) y)         -- pure, in place
cmapM (\(Velocity v) -> liftIO (print v))             -- effect
cmap  (\(Velocity vx vy, Position px py)              -- group; write Position
      -> Position (px + vx) (py + vy))
cmapM (\(Entity e, Ttl t) -> liftIO (print (e, t)))   -- Entity is readable
cmap  (\(Velocity vx vy) -> (Health 10, Score 1))     -- two outputs
```

A tuple is a *group of components*, never a component whose value is a pair. A
component that really is a pair must be a `newtype`. That is what removes the
old ambiguity: `((a, b) -> b)` can no longer mean either a pair-valued component
or a two-component join.

`Entity` is a virtual component. It has no store and no array; reading it echoes
the id of the row the loop is already on. It can appear anywhere in the group,
so `(Entity e, Position p)` and `(Position p, Entity e)` both work; a group needs
at least one real component for there to be rows to iterate.

The join form takes a tuple and *returns* the component to write, so which side
is written is stated rather than implied by argument order. Both
`(a, b) -> a` and `(a, b) -> b` are fused joins now, so the tuple order no
longer decides whether you get the fast path.

One annotation is still needed in the snippet above, and it is a real cost:
`Position x y <- getC e`. The pattern match is what fixes the component — a bare
`p <- getC e; print p` does not typecheck, because `print` accepts any type, so
the component is genuinely ambiguous.

The old effectful ambiguity is gone. `cmapM` has type
`(group -> System w result) -> System w ()`, so a body ending in `pure ()`
fixes `result = ()` by unification; no `:: System World ()` annotation is
needed. The same applies to effectful bodies over `Entity`.

That is the shape of a system, but not the shape of a game: no despawning, no
spawning from inside a system, no markers, no second component set.
[`examples/Asteroids.hs`](examples/Asteroids.hs) is a whole runnable program —
enemies, bullets, a fixed timestep, expiry by TTL, and death by health. Run it
with `cabal run asteroids`. It is worth reading before the rest of this file,
because it shows what the API costs in lines as well as what it looks like.

One caution it makes concrete: **you cannot delete from a store while iterating
it.** `delete` swap-removes, so the element moved into the hole is skipped.

Collect the entities first, then delete; `Asteroids.hs` shows the pattern.

## The public API

| 想做什么 | 名字 |
|---|---|
| 建世界、跑系统 | `World`, `newWorld`, `System`, `runSystem`, `Component` |
| 实体生命周期 | `Entity(..)`, `spawn`, `despawn` |
| 单个实体的组件 | `getC`, `insertC`, `deleteC` |
| 遍历与查询 | `cmap`, `cmapM`, `cmapPar`, `cmapParWith`, `cfold`, `ccount`, `ccollect`, `forMemberC` |

That is 19 names, all exported by `Olmecs`. The naming rule is positional:
whole-store queries carry a `c` prefix (`cmap`, `cmapM`, `cmapPar`, `cfold`,
`ccount`, `ccollect`), operations on one entity's component carry a `C` suffix
(`getC`, `insertC`, `deleteC`, `forMemberC`), and lifecycle/system verbs are
plain (`spawn`, `despawn`, `newWorld`, `runSystem`).

Everything else lives in its own module and is not re-exported:

- `Olmecs.Game` is the implementation of that list and is no longer a separate
  public module; import `Olmecs`.

- `Olmecs.Store` / `Olmecs.Component` — a bare store with no world, for code
  that holds one and wants direct access.
- `Olmecs.Lane` — `cmapV` and `laneMap`, the store-level vectorised kernels. A
  game does not need them: the `cmap` join covers `position += velocity`.
- `Olmecs.Focus` — the `HasStore`/`NewWorld` machinery, needed only when you
  write a combinator that is polymorphic in the world.
- `Olmecs.Simd`, `Olmecs.SimdArch`, `Olmecs.SimdLanes`, `Olmecs.Soa`,
  `Olmecs.Arch`, `Olmecs.World`, `Olmecs.Reactive` — alternative engines,
  each with its own trade-offs.

So `cmap`, `cfold` and `laneMap` are not three competing iterators. `cmap` is the
world-level pure iterator over a component group; `cmapM` is the same traversal
with an effectful body. `cfold` is a fold over the same dense array — a result
shape, not another traversal. `laneMap`/`cmapV` are store-level kernels that
never see a world. The old top-level module re-exported all three layers at
once, which is what made the API look larger and less coherent than it is.

## Components

A component is any type whose `Generic` representation is a product of primitive
fields. That is the whole requirement:

```haskell
data Position = Position !Float !Float deriving (Generic, Eq, Show)
newtype Health = Health Int               deriving (Generic, Eq, Show)
newtype Enemy  = Enemy Bool               deriving (Generic, Eq, Show)
```

No `Unbox` instance, no vector instances, no Template Haskell, no registration
step. The store derives the component's byte layout from its `Generic` shape
(`Olmecs.Flat`) and keeps the components in a flat byte array with each field
properly aligned.

Two components with the same underlying representation must still be distinct
types (`newtype Position = Position Float` / `newtype Velocity = Velocity Float`,
not two aliases of `Float`), because the world finds a store by component type.

### What this replaced

Components used to need `Unbox`, and an earlier version of this section argued
about how many lines that took: six with `deriving newtype`, or ~20 by hand for
the hot pair. **Both numbers are now historical.** The generic byte layout covers
the hot pair without hand-written instances, so the `StorageOf` /
"newtype over a tuple" workaround is gone too.

There is one thing worth knowing about the layout rather than the API: a
component whose fields are all `Float` is eligible for the fused vector path
(`FloatOnly` enforces it at compile time), and no instance declares that — it
follows from the field types. The common two-field case is the one that matters:
the layout is interleaved, so a single `addps` covers two entities' worth of both
fields, which is why `Position += Velocity` runs at 0.169 ns/entity.

See [`examples/Asteroids.hs`](examples/Asteroids.hs) for a complete game (162
lines, no `Unbox` anywhere) using exactly the declarations above.

## Folding over a component set

Most queries are folds. Counting entities, summing a field, taking the worst
`Health`, "is any `Ttl` expired" — all of them are one `cfold`:

```haskell
ttlTotal <- cfold (\acc (Ttl t) -> acc + t) 0
worst    <- cfold (\acc (Health h) -> max acc h) 0
bodies   <- cfold (\acc (Bullet _) -> acc + (1 :: Int)) 0
```

None of those need a type application. The lambda names a constructor, so the
component type comes from the argument — which is the difference between this
and `ccount`.

There is one fold it does *not* replace, because it is a fold over nothing:
`ccount`. `ccount :: System w Int` takes no value and returns a plain `Int`, so
nothing in a call to `ccount` mentions the component at all. It is genuinely
ambiguous and must be applied to a type:

```haskell
n <- ccount @World @Bullet    -- no way around this
```

If you would rather not write that, fold instead — same result, no annotation:

```haskell
n <- cfold (\acc (Bullet _) -> acc + (1 :: Int)) 0
```

`(1 :: Int)` is doing work there: without it the accumulator defaults to
`Integer` and GHC warns. That is one annotation instead of two, on the value
rather than the type, and it disappears entirely when the accumulator is
otherwise pinned (e.g. by being returned from a function with an `Int`
signature).

`cfold` walks the store's dense array directly, without materialising a
component list. On 100 000 components it measures **0.074 ms** against
**1.9 ms** for `denseComponents` plus a list fold, with identical results.

## What was deliberately dropped from apecs

| apecs | olmecs | why |
|---|---|---|
| `makeWorld` (TH) | `type GWorld = World '[Position, Velocity]` | no TH; the type is the world |
| `Component` class + `Storage` family | none | the store's element type is the component |
| `ExplInit/Get/Set/Destroy/Members` classes | concrete `SparseSet`, fused primitives | removes per-entity dictionary dispatch |
| `SystemT w m` over any monad | `ReaderT w IO` | stores are mutable arrays; a `MonadIO` version would add nothing here |
| `Cache n (Map c)` stores | sparse set | the whole point |
| tuple components, `Not`, `Filter`, `Maybe` | not yet | see below |
| apecs-gloss / apecs-physics / apecs-stm | not ported | out of scope for this prototype |

## Status

This is a working prototype with a real test suite, not a released library.

Working: two complete storage engines (archetype and sparse set), entity
allocation with free-list reuse, compile-time store lookup via `Generic` for the
sparse engine, aligned joins for the archetype engine, single- and two-component
fused systems, single-entity operations, membership queries. No Template
Haskell anywhere in the library.

Tested: directed tests across 12 suites plus four QuickCheck properties (200 cases each),
across both engines — insert/overwrite/delete, swap-removal correctness,
archetype index alignment after arbitrary removals, entity-id reuse, model
equivalence over random operation sequences, sparse-set round-tripping.

Writing those tests found four real bugs, all now fixed:

1. sparse sets did not grow, so over-inserting wrote out of bounds (segfault);
2. `swapRemoveAt` read the departing entity lazily, so the swap clobbered it
   before the lookup;
3. removing an entity from a multi-component archetype via the single-component
   `removeFrom` left the arrays misaligned;
4. `Role`/`Gen` index bookkeeping when a removed entity was the last entry.

Not done: queries that span more than one archetype (the current
`eachJoinArch` takes one archetype; a multi-archetype query needs a fold over
archetypes and is straightforward but unexercised); `Not`, `Maybe`, `Filter`
pseudocomponents; `Storable`/`Prim` component variants for GPU work; benchmarks
of build/despawn churn; a dynamic (runtime-selected) archetype set, which would
be slower by construction and is deliberately not offered.

## Building

`olmecs.cabal` is the **source of truth** for the package metadata — it is
committed, and edited by hand. The Nix derivation is generated from it:

```bash
cabal2nix . > pkg.nix     # after changing components or dependencies
```

`flake.nix` wires `pkg.nix` into a GHC 9.14 package set. There is no Hix and no
hpack: an earlier revision generated the Cabal file from `flake.nix` via Hix,
but that also meant the compiler version was pinned to Hix's own nixpkgs, which
had no GHC 9.14. Owning the `.cabal` file directly removes that coupling.

```bash
nix develop                        # dev shell: GHC 9.14, cabal-install
nix build                          # build the library
nix build .#full                   # build everything, run every test suite
nix flake check                    # same, via the checks output
```

Everything lives in one place now, so the workflow is the ordinary Cabal one:
edit `olmecs.cabal`, regenerate `pkg.nix` if components moved, build.

### Component names are load-bearing

The Hix-era note applies to any future generator that keys components by name:
tests and benchmarks must not share a name, or one silently disappears. Here the
suites are `sparse-test`/`group-test`/`archetype-test`/`component-test`/
`world-test`/`reactive-test`/`flat-test`/`soa-test`/`simd-test`/`simdarch-test`/
`simdlanes-test`/`broadphase-test`. The benchmarks live in `../ecs-benchmark` and
do not share component names with the test suites.
### Scripts

`scripts/` holds the test driver:

```bash
nix develop -c ./scripts/test.sh        # all Cabal test suites
```

`nix build` runs the suites as Cabal test suites too, which is the authoritative
path for correctness. There is no benchmark script: benchmarks are built and run
by `../ecs-benchmark/scripts/build.sh` and `run.sh`.

### How to measure this project

Three separate effects will otherwise produce numbers that are wrong by up to
2×. All three were hit while writing the sections above:

1. **Pin the CPU.** Without `taskset -c N` the same binary moves between 0.13 and
   0.60 ns/visited. With pinning, run-to-run spread drops under 1%.
   `../ecs-benchmark/scripts/run.sh` does this.

2. **Do not compare variants inside one binary.** Two copies of a vector loop in
   one binary interact: the same kernel measured 0.131 alone and 0.252 with a
   second, never-called one linked in. Build one variant per binary.

3. **Do not trust a single build's absolute value.** The same source, recompiled,
   is stable — but moving the hot loop a few dozen bytes changes whether it
   straddles a cache line, worth up to 2×. Compare *minima across several builds*
   and treat anything under 1.3× between compilers as identical. This is why the
   README states GHC 9.12 and 9.14 perform the same, after briefly claiming each
   was 1.9× faster than the other.

`nix run .#gen-cabal`-style regeneration no longer exists: `olmecs.cabal` is
committed, and `pkg.nix` is derived from it with `cabal2nix`.

GHC 9.14 or newer is required. The floor moved from 9.12 because 9.14's native
code generator can lower 128-bit **integer** SIMD (`paddd`, `paddq`), which 9.12
rejects with `Unsupported vector instruction ... Please use -fllvm`. Floating
point SIMD works on both and performs identically.

### Broad phase and compiled queries

A single SIMD archetype is not a world. `Olmecs.BroadPhase` adds the missing
layer: each archetype carries a component bit set, and a query tests masks to
decide which archetypes to touch. The test is one `and` plus one compare per
archetype, once per query — not per entity.

Measured on the mask machinery alone, query cost is **flat at 17–19 ns from 1 to
63 archetypes**, so a fragmented world does not make query setup blow up.

The non-obvious half was **compiled query plans**. `matching` rebuilds its
result list on every call, and that allocation dominated:

| piece | ns/query |
|---|---|
| mask walk over the registry | 8.2 |
| `matching` (walk + build list) | 38.9 |
| **list-building alone** | **30.7** |

`compilePlan` computes the matched set once and stores the entries directly, so
`runPlan` is a list walk with no allocation. That is worth 16.3 ns per query,
which at a 100-entity query is 16% of the whole per-entity budget — and took
`sparse-1` from 0.916 to 0.265 ns/visited.

Contract: register every archetype, then compile. `addArchetype` invalidates an
existing plan and the type cannot enforce that.

### Every scenario, through the game API

These are `newWorld` / `spawn` / `cmap` / `getC` numbers, not engine-kernel calls.
Full methodology and all frameworks are in `ecs-benchmark/results/RESULTS.md`.

| scenario | olmecs | hecs | ratio |
|---|---|---|---|
| shapes-f32x2 | 0.929 | **0.482** | 1.9x slower |
| shapes-f32x4 | 1.735 | **1.031** | 1.7x slower |
| shapes-f32x8 | 3.320 | **1.275** | 2.6x slower |
| three-components | 1.285 | **0.764** | 1.7x slower |
| multi-query | 0.730 | **0.541** | 1.4x slower |
| structural | **19.145** | 47.019 | 2.5x faster |
| sparse-1 | 1.079 | **0.656** | 1.6x slower |
| sparse-10 | 0.997 | **0.477** | 2.1x slower |
| sparse-50 | 0.986 | **0.541** | 1.8x slower |
| sparse-90 | 0.984 | **0.515** | 1.9x slower |
| sparse-100 | 0.919 | **0.506** | 1.8x slower |
| random-access | **10.165** | 16.240 | 1.6x faster |
| lifecycle | **26.17** | 29.410 | 1.1x faster |
| many-archetypes | 0.625 | **0.261** | 2.4x slower |

olmecs beats hecs on `random-access`, `lifecycle` and `structural`, and loses the bulk scenarios. Tuned apecs
also beats olmecs on `random-access` (1.912 vs 10.165), because a cache lookup
is one tag read plus one array index. The bulk losses are the cost of scalar
typed-component iteration; the SIMD engines above do not change it because
they are not on `Olmecs`' export list. The reasons are specific:

- **random-access (1.6x faster than hecs)** — `entity -> slot` is two dependent
  reads; hecs' `entity -> archetype -> offset` is more. A tuned apecs cache is
  flat, which is why it wins this row outright.
- **lifecycle (1.1x faster)** — `spawn` pays the allocator plus one insert per component; `despawn` also walks every store.
- **many-archetypes (2.4x slower)** — olmecs has one dense `Position` array, so
  this is just the single-component `cmap` cost; it is not a broad-phase loss.
- **bulk shapes (1.7–2.6x slower)** — the game API's `cmap` is scalar.

#### Single-entity access is latency, and there are two ways to pay it

`random-access` is the one row olmecs still wins, and the interesting part is why:
`10.19 ns/lookup` against `0.678` for a bare array read of the same data. Almost
all of the 9.8 ns difference is not arithmetic — it is that `getC` reads
the sparse slot and then, *dependent on that value*, the dense component. Two
dependent random loads per entity, and a loop of them keeps nothing in flight.

There are two honest responses, and the library now offers both:

**If you are reading one entity, keep using `getC`.** Nothing can be
overlapped, and 10.48 ns is the price of the indirection.

**If you are reading many, the store layer has `getManyInto`.** It is not on the
game API (which has no batch read), but it resolves every slot in one pass and
every value in a second. Each pass is a chain of *independent* loads, so the
hardware overlaps them; only the second depends on the first, and by then all
the slots are known. Same work, same answers, **1.43 ns/lookup** on 100 000
shuffled ids — 7.3x better than `getC`, and against hecs' 16.24 that widens the
gap from 1.5x to 11x.

```haskell
-- one scratch and one destination, reused across frames; allocates nothing
scratch <- UM.new n
out     <- UM.new n
getManyInto scratch out 0 pos ids   -- entities without a component get 0
```

`getMany` is the same function allocating its own scratch; it measures 2.4
rather than 1.43, so a per-frame caller should hoist the buffers.

The same shape applies to writing: `insertMany` takes an id vector and a value
vector and hoists the store's `IORef` reads out of the loop. On 10 000 spawns
that is **7.5 -> 4.8 ns/entity**; on pure overwrites it is level (3.81 vs 3.81),
which is reported rather than rounded up, because most of what remains is
somewhere the hoist did not reach.

#### `insertMany` must stay specialisable

Worth recording because it fails silently, and because the specific mechanism in
this paragraph has since changed. When `insertMany` was a `U.Unbox` vector
operation, dropping its `INLINE` pragma made the polymorphic function
unspecialisable at the call site; every read and write then went through the
`Unbox` dictionary, boxed. Identical source, **21.5 ns/entity instead of 4.8**,
with every value still correct. That is what the numbers above measure.

The `Unbox` dictionary is gone — the store is now a flat byte array laid out from
`Generic` (`Olmecs.Flat`), and `insertMany` is a `FlatComp` loop over it with
no `INLINE` pragma. The *lesson* still stands and is why the numbers are kept:
a polymorphic hot loop can lose an order of magnitude to a missed
specialisation with no change in correctness, so if this function is ever
touched, re-measure rather than trusting the review.

Three things this table is *not* evidence for:

1. **Not against AVX.** olmecs is limited to 128-bit SSE by the no-LLVM
   constraint. `shapes-f32x8` is the narrowest bulk margin (1.7x) and the one
   most likely to invert: a 128-bit `addps` moves four floats whatever the
   component width, so wider components favour hecs' already-wide scalar loop.
   At f32x16 hecs would probably win.
2. **Not multithreaded.** Every figure is single-threaded. bevy and shipyard
   both have parallel executors that are not being used, so their numbers are
   not their best case. See the threading section.
3. **Not out of cache.** The dense workloads are 10 000 entities, about 80 KB of
   components — comfortably in L2. At millions of entities the ordering would be
   decided by DRAM rather than by loop quality.

### Multithreading

`Olmecs.SimdLanes.joinSimdRange` runs the vectorised join over a half-open
entity range. Ranges are disjoint byte ranges of the same arrays, so workers
share nothing and need no synchronisation.

Workload: 1 M entities, all with position and velocity — large enough that
dispatch is not the whole cost. Measured on 12 cores with `+RTS -N`:

| capabilities | ns/visited | speedup |
|---|---|---|
| 1 | 0.261 | 0.7x |
| 4 | **0.080** | **2.4x** |
| 12 | 0.089 | 2.1x |

**The speedup peaks at 4 cores and gets worse at 12.** That is not a weakness in
the code, it is the memory system saturating. At 4 capabilities the loop moves
24 MB per pass in 80 µs, which is **300 GB/s** — far above DRAM, so the 16 MB
working set must be living in L3. Twelve cores demand ~900 GB/s from the same
L3, which it cannot supply, so extra cores buy nothing.

The consequence: **this workload is bandwidth-bound, so no framework can deliver
a 12x speedup on it.** For comparison, the Rust frameworks at 1 M entities, each
through its own parallel API:

| implementation | ns/visited | speedup from its own single-thread |
|---|---|---|
| bevy_ecs 0.20 `par_iter_mut` | **0.088** | 12.2x at 10 K entities |
| olmecs `joinSimdRange` | 0.089 | 2.1x |
| rayon baseline | 0.226 | 0.7x (slower!) |
| shipyard 0.11 `par_iter` | 0.483 | 2.2x |

bevy and olmecs land at the same 1 M-entity cost. bevy's much larger speedup
is a different regime: at 10 K entities the working set is 80 KB and fits in
per-core L1/L2, so each core gets its own bandwidth. That is why the two numbers
do not contradict each other.

Two caveats on the olmecs figure:

- Threads are forked per call. At 1 M entities that is ~200 µs of work against a
  few µs of fork cost, so it is not the limiter here — but it would be at
  10 K entities, and a persistent worker pool would be needed before quoting
  parallel numbers at that size.
- The split is one archetype's entity range. A world with many archetypes could
  additionally distribute them across workers, which would help when individual
  archetypes are small. Not implemented.

#### The range join used to write past the end of its range

`joinSimdRange` rounds work up to whole 128-bit vectors; the arrays carry 16 bytes
of trailing slack for exactly that reason. The bug was assuming that slack covers
every range. It covers the **last** one. For any interior range the overshoot
lands on the first entity *after* `end`.

Sequentially that silently advances one entity twice. In parallel — which is the
whole reason the range API exists — two workers write the same 16 bytes, and the
boundary entity is advanced twice, non-deterministically:

```
seven ranges over 1000 entities  ->  entities 143, 286, 429, 572, 715, 858
                                     all ended at 2.0 instead of 1.0
```

The vector loop now stops at the largest multiple of four that is `<= nfloat`,
and a scalar tail covers the remaining 0–3 floats without crossing `nfloat`. The
fix costs nothing measurable: the three width rows are bit-identical before and
after (0.127 / 0.249 / 0.686 ns/entity).

**Why the existing tests missed it.** `test/simdlanes` only ever called
`joinSimdN`, the whole-array variant, where the overshoot lands in slack and is
invisible. `joinSimdRange` had no direct test at all. There are two now: one
sweeps every `(lanes, entities, start, end)` combination in a small matrix and
checks that exactly `[start, end)` was touched, the other reproduces the
parallel split above with 1, 2, 3, 5, 7 and 12 chunks.

The parallel benchmark in the cross-framework suite did not catch it either, and that is worth
noting rather than glossing over: 1 M entities over 12 chunks gives a chunk size
of 83,334, which is **even**, and an even number of entities in two lanes is a
whole number of vectors. The bug was hidden by an accidental property of one
configuration.

### One store type: `Olmecs.Component`

The library historically had six storages with six interfaces — `SparseSet`,
`Arch`, `Arch2`, `ArchN`, `Simd2`, `SoaArch` — and the user had to pick one. That
choice locked a program into it, and making it required knowing how the library
is implemented rather than what the program needs.

`Olmecs.Component` replaces that with one type:

```haskell
import Olmecs.Component   -- the store layer: no world, no system

data Position = Position !Float !Float deriving (Generic)
data Velocity = Velocity !Float !Float deriving (Generic)

main = do
  p <- newStore @Position 1000
  v <- newStore @Velocity 1000
  fillStore v 1.0
  addStore p v          -- p += v, one addps per four floats
```

**There is one store, and nothing chooses it.** An earlier revision picked
between a packed SIMD array and a sparse set from the component's `Generic`
shape, with a whole type family devoted to the choice. That layer existed only
because a sparse set needed `U.Unbox` while the SIMD array did not. Both now go
through the same flat byte layout derived from `Generic`, so the choice is gone:
`Store c` is a sparse set, and its dense array happens to be exactly the
interleaved float layout a vector loop wants.

The consequence for the user is that declaring a component costs one clause:

```haskell
data Position = Position !Float !Float deriving (Generic)
```

No `Unbox`, no vector instances, no Template Haskell. `Position` gets two lanes,
an eight-float record gets eight, and a record with an `Int` in it is stored just
as happily — its lanes are simply not eligible for the vector path, which
`FloatOnly` enforces at compile time.

#### Two joins at the store layer: `addStore` and `cmapV`

__These are store-layer functions, not the game API.__ They take `Store c`, not a
world, so they live in `Olmecs.Component`; a game gets the same effect from
`cmap`'s join form:

```haskell
cmap (\(Velocity vx vy, Position px py) -> Position (px + vx) (py + vy))
```

Reach for the store functions when you hold two stores and nothing else -- a
tool, a loader, a benchmark. Measured on 10 000 two-float entities, CPU-pinned:

| call | ns/entity | when |
|---|---|---|
| `addStore p v` | **0.17–0.25** | both stores share a dense order |
| `cmapV laneAdd p v`, same order | **0.81** | any order |
| `cmapV laneAdd p v`, different order | **3.3** | any order |

`addStore` is one `addps` per four floats, because with no entity identity index
`i` means the same entity on both sides. That holds when both stores were filled
together and neither had a deletion.

`cmapV` does not need to be told which case it is in. It compares the two dense
entity arrays first -- a linear walk, 0.49 ns/entity when they match and exits at
the first mismatch -- then zips with the vector loop or falls back to resolving
each entity's slot. The 0.56 ns/entity between the first two rows is that check.

So the rule is no longer "pick the right one": `cmapV` is safe everywhere and
finds the fast path when it exists. `addStore` remains for the case where you
already know the orders agree and want the last 0.56 ns/entity -- and it is a
compile-time choice, since its `SameWidth` constraint also states the layout.
#### `Olmecs.World`: several archetypes, one query

A single pair of stores is only the whole story when the world has one component
set. Real worlds have several, and `Olmecs.World` makes them queryable as one
thing:

```haskell
w <- newArchWorld
posId <- componentId w
velId <- componentId w
addArchetypeTo w (maskOf [posId, velId]) 1000 (pos, vel)
addArchetypeTo w (maskOf [posId, velId, tagId]) 500 (pos2, vel2)

q <- compileQuery w (maskOf [posId, velId])   -- matches both
runQuery q $ \(p, v) -> cmapV laneAdd p v
```

`compileQuery` builds the matched set once; `runQuery` walks it. Building the
list per call measured 30.7 ns of a 38.9 ns query, which is why the two are
separate — compile after the archetypes are registered, then run per frame.

**The archetype world type is called `ArchWorld`, not `World`.** `World` is now
the sparse-set world (`World '[Position, Velocity]`), and a name that means one
thing in `Olmecs.World` and another in `Olmecs.Focus` would make every
program importing both ambiguous.

#### Against hecs, on a multi-archetype world

#### Against hecs, on a multi-archetype world

Same workload as the Rust side's `many-archetypes` scenario: 8000 entities over 8
component-set combinations, a query touching a component present in all of them.
CPU-pinned, from `results/RESULTS.md` (2026-12-04).

| implementation | ns/visited | vs hecs |
|---|---|---|
| shipyard 0.11 | **0.226** | 1.16x faster |
| hecs 0.11 | 0.261 | 1.00x |
| bevy_ecs 0.20 | 0.600 | 2.3x slower |
| **olmecs `cmapV laneAdd`** | **0.754** | **2.9x slower** |
| specs 0.20 | 2.433 | 9.3x slower |

The archetype selection costs nothing measurable -- 8 mask tests per query
against 8000 entities -- so olmecs' 0.754 is the transform, not the query.

**It is 0.49 ns of order check plus 0.25 ns of vector zip.** `cmapV` compares the
two dense entity arrays before deciding how to join, and on this workload the
orders agree, so the check runs to the end of every array on every call. That is
the price of making `cmapV` correct without the caller having to know the order.

`addStore` skips the check (it requires the orders to agree at the type level)
and lands back at ~0.25 ns/visited. A cached order token would let `cmapV` skip
the scan too, and is the obvious next optimisation; it is not implemented.

**So the honest summary: hecs still wins this scenario, by about 3x, and the
gap is the automatic order check rather than the join itself.** Most ECS work is
"component += component"; if the stores are known to be in lockstep, `addStore`
is the fast path. `cmapV` buys correctness for the case where they are not.

#### `Olmecs.Reactive`: callbacks on write

A reaction observes every write, so it has to sit between the caller and the
storage. The tempting place is a hook inside `Store` — but that puts a branch in
the hottest path so that most worlds pay for a feature they never use.

So it is a wrapper:

```haskell
plan  <- newStore @Position 1000        -- writes cost exactly what they did
rplan <- newReactiveStore plan reaction -- writes fire the callback

writeStore plan 0 0 1.0                 -- silent
writeReactive rplan 0 0 1.0             -- fires
```

Both views share one storage, so a write through either is visible through the
other; only the reactive view fires. This is the shape apecs uses —
`Reactive r s` wraps store `s` — for the same reason.

A `Reaction` receives the entity index, the lanes before, and the lanes after:

```haskell
Reaction $ \entity (oldL, oldR) (newL, newR) -> ...
```

That covers the three uses apecs documents:

| use | how |
|---|---|
| log every change (`Printer`) | ignore the values, log the index |
| count entities (`ComponentCounter`) | increment per write |
| maintain a secondary index (`EnumMap`) | update the key → entity map |

`printer` and `counter` are provided; anything else is a `Reaction` value.

Reactions are records rather than a type class, so a store can be given a
different one at runtime with `setReaction`. `withReaction` installs a temporary
one and restores the previous even if the action throws — via `mask`, so a
failed reaction cannot leave the store with a temporary installed.
#### One transform entry: `cmapV`

`cmapV` takes a `LaneOp` instead of a function:

```haskell
cmapV laneAdd pos vel        -- addps
cmapV laneSub pos vel        -- subps
cmapV laneMul pos vel        -- mulps
cmapV laneDiv pos vel        -- divps
cmapV laneMax pos vel        -- scalar: GHC has no maxps
cmapV (laneOther f) pos vel  -- scalar: any function
```

The operator is resolved to a concrete `FloatX4#` function **before** the loop,
so the body of the fast path is a bare `addps` with no branch. The four operators
with an instruction get it; `laneMax`, `laneMin` and `laneOther` walk lanes one
at a time, because no instruction applies an arbitrary function -- or a vector
compare -- to four floats at once.

There used to be a second entry, `cmap`, taking a function on whole components.
It was removed rather than deprecated: it assumed dense index `i` meant the same
entity in both stores, which a sparse set does not guarantee. For an arbitrary
float operation on entity-paired stores, `laneOther f` is the honest spelling.

##### Why not one entry that takes a function

The natural wish is `cmapV` taking `forall a. Lane a => a -> a -> a` so one call
serves both the vector and scalar case. It was built and measured:

| design | result |
|---|---|
| one entry taking a rank-2 lane function | **3.93 ns/float** -- GHC cannot specialise a rank-2 argument; every call paid dictionary passing and boxed the vector wrapper, 40x slower than the direct loop |
| rewrite rules matching named operations | works, but only matches named ops, not bare `+`, and needs one rule per operation × call shape |
| a data type (`LaneOp`) resolved before the loop | the current design: the operator is known statically, the loop is monomorphic, and the same entry serves vector and scalar ops |

The rank-2 failure is the load-bearing lesson: it is not a missing pragma, it is
that specialisation does not cross a rank-2 argument.
The second worked but was rejected on maintenance grounds: GHC's own
`Class op +` rule preempts matching on `+`, so users would have to write the
library's named operations inside their lambdas, and every variation in how they
wrote it would need another rule.

##### On `max` and `min`

`cmapV laneMax` falls back to the scalar loop. GHC exposes no `maxps`/`minps`
primop and no vector comparison that yields a vector mask. Building lane-wise
max from `unpackFloatX4#` plus four scalar compares plus `packFloatX4#` was
implemented and measured: **0.491 against 0.492** for plain scalar — the four
conditional jumps cost exactly what the parallelism would have saved. If GHC
ever exposes `maxps`, only `laneOpOf` changes.

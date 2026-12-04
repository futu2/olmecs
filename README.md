# dynamecs

A fast, generic entity-component-system for GHC ≥ 9.12.

*dynamecs* — from δύναμις (*dynamis*), "power, capability".

dynamecs is a from-scratch ECS that keeps none of apecs' legacy API. There is no
Template Haskell, no `Component` class, no `Storage` associated type family, and
no `makeWorld`. A world is a list of component types; a component is any unboxed
type the world has a store for, found by type at compile time.

## Performance

There are **two layers**, and they have very different numbers. Conflating them
is easy, and the benchmarks in this repository used to do exactly that: they
called the engine kernels directly and printed the result as dynamecs' row next
to hecs.

| layer | what you import | `pos_vel`, ns/visited | vs hecs |
|---|---|---|---|
| **standard game API** | `Dynamecs` (`newWorld`/`spawn`/`mapC`) | **1.49–1.60** | ~3× slower |
| SIMD archetype engine | `Dynamecs.SimdLanes` / `SimdArch` | **0.127–0.251** | 1.9–3.8× faster |
| hecs 0.11 | — | 0.481–0.532 | 1.00× |

The game API is what a game writes; the SIMD engines are separate modules where
you build an archetype array yourself. Both are real, and both are measured;
the rest of this section documents the engines because that is where the
performance work is. If you want the headline "3.1× faster than hecs", it is
the second row, not the first.

The engine numbers are narrow and hard-won, and two earlier README revisions got
them wrong in opposite directions. What follows is the current state and the
measurement discipline that produced it.

### The specialised engines

All figures: one x86-64 machine, GHC 9.14.1 `-O2` and rustc 1.99 `--release`,
process **pinned to one core** (`taskset -c 6`), best of 5–8 runs, each variant
in its own process.

**Every row below is a direct call to an engine kernel, not the game API.**
Each is an entity-matched ECS query (find the entities that have both
components, update them). Each row is measured in **its
own process**, which is part of the protocol — see the warning under this table:

| storage | ns/visited | vs hecs |
|---|---|---|
| **`SimdArch.joinSimd`** (two-float SIMD archetype) | **0.168** | **2.9× faster** |
| **`SimdLanes.joinSimdN`** (shape-generic SIMD archetype, 2 lanes) | **0.127–0.251** | **1.9–3.8× faster** |
| hecs 0.11 | 0.481 | 1.00× |
| `Arch.forEachPair` (scalar archetype) | 1.726 | 3.6× slower |
| `Store.forEachJoin` (sparse set) | 2.41 | 5.0× slower |

**`SimdLanes` has a range, not a point, and that is not a rounding error.** The
same source measured in a binary that contains only that benchmark gives
**0.127**; measured in a binary that also contains the `SimdArch` benchmark it
gives **0.251**. Both are reproducible to four digits (0.1271 / 0.1271 and
0.2507 / 0.2508, five alternating runs). `SimdArch` moves less: 0.168 alone,
0.170 when sharing a binary.

So the honest statement is: `SimdArch` is the storage whose number you can quote
as a single figure. `SimdLanes` is at least as fast in its best layout (0.127)
and slower than `SimdArch` in an unlucky one (0.251) — code alignment decides,
and the source is identical. An earlier revision of this table listed both as
0.168, which was neither measurement, and reported the shape-generic storage's
best case as if it were its only case.

This is the same trap the section "Code layout" below documents at 2×; it is
called out here because the headline table is where it does the most damage.

**Component width** (same workload, `position += velocity` over `L` floats,
1000 entities each):

| component | dynamecs `SimdLanes` | hecs | ratio |
|---|---|---|---|
| f32x2 (8 B) | **0.127** | 0.481 | 2.9× faster |
| f32x4 (16 B) | **0.249** | 1.015 | 3.1× faster |
| f32x8 (32 B) | **0.687** | 1.265 | 1.7× faster |

#### The f32x8 row is a bandwidth reading, not a SIMD penalty

An earlier revision of this file said dynamecs "scales worse with width" because
a 128-bit `addps` moves only four floats and a wider component needs
proportionally more instructions. That sounded plausible and was **wrong**. The
give-away is that the cost grows by 5.4× for 4× the data — superlinear, which
instruction count alone cannot cause.

Measuring the same loop at equal *work* rather than equal *entity count* shows
what is actually happening. Every row below is the identical `joinSimdN`, with
only the archetype's shape changed:

| bytes moved | f32x2 | f32x4 | f32x8 |
|---|---|---|---|
| 16 KB | 0.1245 | 0.1244 | 0.1245 |
| 31 KB | 0.1237 | 0.1236 | 0.1237 |
| 62 KB | 0.1231 | 0.1231 | 0.1231 |
| 125 KB | 0.1228 | 0.1228 | 0.1227 |

**ns per float is flat across widths.** One `addps` per four floats, whatever the
component shape, exactly as the storage design intends. A `f32x8` component is
not slower per byte than a `f32x2` one.

What does depend on shape is the working set at a fixed entity count. The
benchmark holds 1000 entities, so:

| shape | bytes (pos + vel) |
|---|---|
| f32x2 | 16 KB |
| f32x4 | 32 KB |
| f32x8 | **64 KB** |

64 KB is where this kernel's per-float cost steps up. So `f32x8` looks 5.4× worse
than `f32x2` when it is really 4× the data at the same per-byte rate, plus a
small step over a cache boundary. Confirming the mechanism: at 1000 entities
`f32x8` costs 0.1231 ns/float, but the *same* 64 KB moved as 2000×`f32x4` also
costs 0.1231, and as 4000×`f32x2` also 0.1231.

The practical consequence is the opposite of the old claim: there is nothing to
fix in the `addps` path for wide components. If a wide-component workload looks
slow, the lever is data layout and how much of it is streamed per pass — and
that is true for every width equally.

**Heads up for anyone re-deriving this.** These numbers move with code layout.
The same source compiled twice is stable, but a probe that hoists `reps` into a
different position in the function measured 0.0623 ns/float where the version
above measured 0.1237 — a clean 2× from nothing but where the constant lives.
Compare shapes *within* one build (as the table above does), never across builds.


**Different semantics — index-aligned, not entity-matched.** `Simd.join2`
requires element *i* of one array to be the same entity as element *i* of the
other. That is a narrower contract than an ECS query, so it is listed separately:

| storage | ns/visited | contract |
|---|---|---|
| `Simd.join2` | 0.131 | index-aligned arrays |
| `Simd.join2` vs `SimdArch.joinSimd` | 0.131 vs 0.168 | `join2` skips the entity match |

**Other frameworks**, bulk `pos_vel`, each through its own query API. These come
from `ecs-comparison/results/RESULTS.md` (the benchmark repo alongside this one),
which measures many more scenarios:

| framework | sparse-100 | sparse-1 | f32x8 | random access |
|---|---|---|---|---|
| rust bare array | 0.181 | 0.193 | 3.680 | **0.698** |
| **hecs 0.11** | **0.532** | **0.685** | **1.265** | 14.33 |
| shipyard 0.11 | 1.063 | 1.437 | 1.169 | 45.72 |
| bevy_ecs 0.20 | 1.062 | 3.961 | 2.349 | 11.70 |
| specs 0.20 | 3.227 | 96.88 | 12.60 | n/a |
| **dynamecs `SimdLanes`** | — | — | **0.742** | — |

hecs leads every bulk scenario in that suite. dynamecs beats it on the rows it
implements — `shapes-*` and, via `Dynamecs.BroadPhase`, the `sparse-*` family —
and the cells marked `—` above are simply not wired into this table yet. See
"Every scenario, measured" below for the fuller picture.

### Why the SIMD archetype wins, and why the others lose

The difference is instruction count and loop structure, not the storage idea.

- **`SimdArch.joinSimd`** moves two entities' whole component with one `addps`.
  A vector is 8 bytes per entity (two floats), so a 128-bit register holds two
  entities. Four instructions per two entities.
- **hecs** compiles to two *scalar* `addss` per entity plus four `movss` — six
  instructions per entity, and its iterator abstraction prevents the compiler
  from vectorising it. Its loop was checked by disassembly; it contains no
  `addps`.
- **`Arch.forEachPair`** is the same archetype idea without SIMD: correct, but
  scalar, so it pays the code-generation cost below.
- **`Store.forEachJoin`** additionally probes a sparse array per entity, adding
  a dependent random load. That is the 3.4 ns.

### GHC's scalar codegen versus rustc's

GHC is slower than rustc when neither uses SIMD, and it is worth knowing why,
because it explains why SIMD matters so much here.

| | scalar, no SIMD | auto-vectorised |
|---|---|---|
| GHC 9.14 (NCG) | 0.927 | 0.168 (hand-written primops) |
| rustc 1.99 (LLVM) | **0.495** | 0.138 |

**GHC's scalar loop is 1.87× slower than rustc's** on identical work, because
**GHC's native code generator does no loop unrolling**. rustc's LLVM backend
unrolls 2×, which lets it issue the next iteration's loads before the current
store retires:

```asm
; rustc, 2-way unrolled: 8 independent accesses in flight
movss  (%rsi,%rcx,8),%xmm0      ; entity i
...
movss  0x8(%rsi,%rcx,8),%xmm0   ; entity i+1
add    $0x2,%rcx

; GHC, 1 iteration at a time: each load feeds the next store
movss 16(%r14,%r9,4),%xmm1
movss 16(%rsi,%r9,4),%xmm2
addss 16(%r8,%r9,4),%xmm2
movss %xmm2,16(%rsi,%r9,4)
addss %xmm0,%xmm1
movss %xmm1,16(%r14,%r9,4)
incq   %r9
```

Unrolling by hand in GHC recovers most of the gap — measured 0.556 vs rustc's
0.495, i.e. 1.12× — but 4-way unrolling is *worse* (0.616) because 16 live loads
exceed the register file.

The practical consequence: **SIMD is not an optimisation for dynamecs, it is the
only way it beats hecs.** A 128-bit `addps` gives GHC the 4-way parallelism it
cannot get from its own optimiser.


### The path from 3.37 to 0.127, keeping semantics separate:

**Entity-matched (comparable to hecs' 0.481):**

| milestone | ns/visited | what changed |
|---|---|---|
| sparse set, probe per entity | 2.41 | first working design |
| scalar archetype, aligned arrays | 1.726 | removed the probe |
| **SIMD archetype (`SimdArch`)** | **0.168** | one `addps` per two entities |

**Index-aligned (a narrower contract; not comparable to hecs):**

| milestone | ns/visited | what changed |
|---|---|---|
| derived SoA, scalar | 0.927 | one array per lane |
| SIMD, vector-indexed counter | 0.314 | `addps`, but address rebuilt per access |
| **SIMD, offset-indexed counter** | **0.131** | address is the addressing mode |

The last row is the interesting one: the instruction was already `addps` at
0.314. What changed was that the loop counter stopped being a *vector index*
that GHC had to shift on every access, and became the *float offset* the primop
takes directly — three address instructions per access became one scaled
addressing mode. The same fix is inside `joinSimd`.


### What is established, and what is not

Established:

- **A SIMD archetype beats hecs by 3.1×** on the standard workload, doing the
  same entity-matched query. `SimdArch.joinSimd` = 0.168, hecs = 0.481.
- **Without SIMD, dynamecs is slower than hecs.** The scalar archetype is 2.9×
  slower and the sparse set 6.7× slower. Reporting the SIMD number without this
  would be misleading, which is why both tables are above.
- **GHC's scalar codegen is 1.87× slower than rustc's** on this loop, because
  GHC does not unroll. This is the reason SIMD matters so much here.
- **apecs is far behind either way.** Its `Cache` re-enumerates members on every
  `cmap`, which measured at 80–149 ns/visited when writing both fields — 150–280×
  hecs. That number comes from a separate apecs comparison and is quoted here as
  background, not remeasured in this repository.

Not established, and previously claimed wrongly:

- ~~"dynamecs matches or beats hecs"~~ — an early revision compared a workload
  where dynamecs did one `Double` add against hecs doing two `f32` adds. Invalid.
- ~~"GHC 9.14 is 1.9× faster than 9.12"~~ then ~~"1.9× slower"~~ — both were
  code-layout artefacts. With the CPU pinned they measure the same.
- ~~"GHC's scalar code is faster than rustc's"~~ — that compared GHC scalar
  against rustc's *vectorised* output. At equal vectorisation rustc wins, 0.495
  to 0.927.
- ~~"`Simd.join2` is 4× faster than hecs"~~ — `join2` is index-aligned, not an
  entity-matched query. Comparing them was apples to oranges; the entity-matched
  comparison is the `SimdArch` row.

(`ns/visited` is time per entity actually iterated: the 1000 entities that have
both components, not all 10000 in the world.)

### Reproducing

The Rust harness has a `hecs1` variant running dynamecs' old 1 × `f64` workload,
and the dynamecs benchmarks print their own reference numbers:

```bash
cargo run --release -- hecs     # 2 × f32, 2 adds — the real ecs_bench
cargo run --release -- hecs1    # 1 × f64, 1 add  — the old dynamecs bench
```

```bash
./scripts/bench-simd.sh ghc 3 10   # SIMD kernel, CPU-pinned
nix build .#full -L                # everything, with every test suite
```


## Design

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

The SIMD storages (`Dynamecs.SimdArch`, `Dynamecs.Simd`) are **x86-only**. That
is a real constraint, so here is exactly what it means and what the risk
actually is.

**The instructions emitted are plain SSE2 and nothing else.** Disassembling the
library's own output gives:

```
addps  × 1
movups × 3
```

No `vaddps`, no `ymm`, no `vzeroupper`. Verified by compiling `Dynamecs.SimdArch`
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
error: "Dynamecs.SimdArch requires an x86-64 target: it uses the FloatX4#
        primops, which only GHC's x86 native code generator lowers to
        instructions. Use Dynamecs.Arch (scalar, portable) or Dynamecs.Soa
        instead."
```

**Portable alternatives, and their cost:**

| storage | portable | entity-matched | ns/visited (x86) |
|---|---|---|---|
| `Dynamecs.SimdArch.joinSimd` | ❌ x86 only | ✅ | **0.168** |
| `Dynamecs.Simd.join2` | ❌ x86 only | ❌ index-aligned | 0.131 |
| `Dynamecs.Soa.joinSoa` | ✅ | ❌ index-aligned | 0.927 |
| `Dynamecs.Arch.forEachPair` | ✅ | ✅ | 1.726 |
| `Dynamecs.Store.forEachJoin` | ✅ | ✅ | 2.41 |

On ARM today you would use `Dynamecs.Arch.forEachPair`: entity-matched and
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
   inside a `data` wrapper — that discovery is what made "Dynamecs.Simd"
   possible at all. The arrays live in a `data Simd2`, and the loops run inside
   a single `IO` action with explicit `State#` threading.

### `Dynamecs.Simd`: the vectorised storage is in the library

The SIMD kernel from the previous section is now a usable module, not a
benchmark. `Dynamecs.Simd` exports `Simd2` — two parallel, 16-byte-aligned
float arrays — plus element access, copy, fill, and the vectorised join:

```haskell
import Dynamecs.Simd

p <- newSimd2 1000        -- 1000 (x, y) pairs, zero-filled
v <- newSimd2 1000
setSimd2 v (1, 1)
replicateM_ 2000 (join2 p v)    -- p += v, four entities per addps

-- verified: after 2000 joins every element is exactly 2000.0
```

Measured through the public API (`bench/simdlib`, one vector loop in the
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
| hand-written primop kernel (`bench/simd`) | 0.235 |
| library `join2` (`bench/simdlib`) | 0.131 |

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

`bench/simd/SimdBench.hs` packs two entities into one 128-bit vector:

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

### SoA storage, derived: `Dynamecs.Soa`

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

Measured with `bench/layout`, same data, CPU-pinned, one variant per process:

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
(`bench/layout`, CPU-pinned):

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

| variant | raw arrays | inside `Dynamecs.Store` |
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
import Dynamecs

-- The world is a list of component types. That is the whole declaration: no
-- store fields to write, no allocator field to remember.
type GameWorld = World '[Position, Velocity]

-- A system is ReaderT GameWorld IO, so it composes with ordinary do-notation.
step :: System GameWorld ()
step = do
  e <- spawn (Position 0 0, Velocity 1 1)
  each (\(Velocity vx vy, Position px py) -> Position (px + vx) (py + vy))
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

`runSystem` appears once, at the boundary between the game and `main`. That is
the whole point of the type: a system can call another system, loop with
`replicateM_`, or run over a list with `mapM_`, and none of that needs the world
passed back in.

`mapC` is the only iterator, and it needs no type application here. The shape of
the lambda picks the traversal, and the constructors fix the components:

```haskell
each (\(Position x y) -> Position (x + 1) y)          -- update in place
each (\(Velocity v) -> liftIO (print v))              -- effect
each (\(Velocity vx vy, Position px py)               -- join; writes Position
      -> Position (px + vx) (py + vy))
each (\e (Ttl t) -> ...)                              -- entity + component
```

The join form takes a tuple and *returns* the component to write, so which side
is written is stated rather than implied by argument order. That is not
cosmetic: an `a -> b -> b` convention is easy to get backwards, and with two
components of the same representation, getting it backwards still typechecks.

One annotation is still needed in the snippet above, and it is a real cost:
`Position x y <- getC e`. The pattern match is what fixes the component — a bare
`p <- getC e; print p` does not typecheck, because `print` accepts any type, so
the component is genuinely ambiguous.

The same is true of an effectful body that ends in `pure ()` or a bare `liftIO`:
write `each (\(Tag _) -> pure () :: System World ())`. That type is not
inferrable because `pure` is polymorphic in the monad, and `mapC` cannot pin it
from the instance alone. The old `eachWith` did not have this problem, because
its signature fixed the result type up front — this is the price of collapsing
four entry points into one, and it is worth knowing rather than being surprised
by.

That is the shape of a system, but not the shape of a game: no despawning, no
spawning from inside a system, no markers, no second component set.
[`examples/Asteroids.hs`](examples/Asteroids.hs) is a whole runnable program —
enemies, bullets, a fixed timestep, expiry by TTL, and death by health. Run it
with `cabal run asteroids`. It is worth reading before the rest of this file,
because it shows what the API costs in lines as well as what it looks like.

One caution it makes concrete: **you cannot delete from a store while iterating
it.** `delete` swap-removes, so the element moved into the hole is skipped.
Collect the entities first, then delete; `Asteroids.hs` shows the pattern.

## The API you use, and what is not here

`import Dynamecs` gives the game-facing surface and nothing else — it re-exports
`Dynamecs.Game`:

| 想做什么 | 名字 |
|---|---|
| 建世界、跑系统 | `newWorld`, `System`, `runSystem`, `Component` |
| 实体生命周期 | `Entity(..)`, `spawn`, `spawnWith`, `despawn` |
| 单个实体的组件 | `getC`, `setC`, `insertC`, `deleteC` |
| 遍历与查询 | `mapC`, `foldC`, `countC`, `collectC`, `forMemberC` |

That is 18 names. Everything else lives in its own module, and the split is by
layer:

- `Dynamecs.Store` / `Dynamecs.Component` — a bare store with no world.
  `cmapV`, `addStore` and the lane operators live here, for code that holds a
  store and wants a vectorised lane kernel (benchmarks, mostly). A game does not
  need them: the join form of `mapC` is `position += velocity`.
- `Dynamecs.Focus` — the `HasStore`/`NewWorld` machinery, needed only when you
  write a combinator that is polymorphic in the world.
- `Dynamecs.Simd`, `Dynamecs.SimdArch`, `Dynamecs.SimdLanes`, `Dynamecs.Soa`,
  `Dynamecs.Arch`, `Dynamecs.World`, `Dynamecs.Reactive` — alternative engines,
  each with its own trade-offs.

So `mapC`, `foldC` and `cmapV` are not three competing iterators. `mapC` is the
world-level iterator (its lambda's shape picks update / effect / entity+component
/ join). `foldC` is a fold over the same dense array — a result shape, not
another traversal. `cmapV` is a store-level kernel that never sees a world. The
old top-level module re-exported all three layers at once, which is what made the
API look larger and less coherent than it is.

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
(`Dynamecs.Flat`) and keeps the components in a flat byte array with each field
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
`Health`, "is any `Ttl` expired" — all of them are one `foldC`:

```haskell
ttlTotal <- foldC (\acc (Ttl t) -> acc + t) 0
worst    <- foldC (\acc (Health h) -> max acc h) 0
bodies   <- foldC (\acc (Bullet _) -> acc + (1 :: Int)) 0
```

None of those need a type application. The lambda names a constructor, so the
component type comes from the argument — which is the difference between this
and `countC`.

There is one fold it does *not* replace, because it is a fold over nothing:
`countC`. `countC :: System w Int` takes no value and returns a plain `Int`, so
nothing in a call to `countC` mentions the component at all. It is genuinely
ambiguous and must be applied to a type:

```haskell
n <- countC @World @Bullet    -- no way around this
```

If you would rather not write that, fold instead — same result, no annotation:

```haskell
n <- foldC (\acc (Bullet _) -> acc + (1 :: Int)) 0
```

`(1 :: Int)` is doing work there: without it the accumulator defaults to
`Integer` and GHC warns. That is one annotation instead of two, on the value
rather than the type, and it disappears entirely when the accumulator is
otherwise pinned (e.g. by being returned from a function with an `Int`
signature).

`foldC` walks the store's dense array directly, without materialising a
component list. On 100 000 components it measures **0.074 ms** against
**1.9 ms** for `denseComponents` plus a list fold, with identical results.

## What was deliberately dropped from apecs

| apecs | dynamecs | why |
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

Tested: 17 directed tests plus four QuickCheck properties (200 cases each),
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

`dynamecs.cabal` is the **source of truth** for the package metadata — it is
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
edit `dynamecs.cabal`, regenerate `pkg.nix` if components moved, build.

### Component names are load-bearing

The Hix-era note applies to any future generator that keys components by name:
tests and benchmarks must not share a name, or one silently disappears. Here the
suites are `sparse-test`/`archetype-test`/`soa-test`/`simd-test` and the
benchmarks are `sparse`/`archetype`/`layout`/`simd`/`simdlib`; keep them
disjoint.
### Scripts

`scripts/` holds the drivers used to produce the numbers in this README:

```bash
nix develop -c ./scripts/test.sh        # all Cabal test suites
nix develop -c ./scripts/bench.sh       # both pos_vel benchmarks
./scripts/bench-simd.sh ghc 3 10        # the SIMD kernel, measured properly
```

`bench.sh` needs the `bench:` prefix (`cabal list-bin bench:sparse`) because a
benchmark's Cabal name is not a package name. `nix build` runs the suites as
Cabal test suites too, which is the authoritative path for correctness.

### How to measure this project

Three separate effects will otherwise produce numbers that are wrong by up to
2×. All three were hit while writing the sections above:

1. **Pin the CPU.** Without `taskset -c N` the same binary moves between 0.13 and
   0.60 ns/visited. With pinning, run-to-run spread drops under 1%.
   `scripts/bench-simd.sh` does this.

2. **Do not compare variants inside one binary.** Two copies of a vector loop in
   one binary interact: the same kernel measured 0.131 alone and 0.252 with a
   second, never-called one linked in. Build one variant per binary.

3. **Do not trust a single build's absolute value.** The same source, recompiled,
   is stable — but moving the hot loop a few dozen bytes changes whether it
   straddles a cache line, worth up to 2×. Compare *minima across several builds*
   and treat anything under 1.3× between compilers as identical. This is why the
   README states GHC 9.12 and 9.14 perform the same, after briefly claiming each
   was 1.9× faster than the other.

`nix run .#gen-cabal`-style regeneration no longer exists: `dynamecs.cabal` is
committed, and `pkg.nix` is derived from it with `cabal2nix`.

GHC 9.14 or newer is required. The floor moved from 9.12 because 9.14's native
code generator can lower 128-bit **integer** SIMD (`paddd`, `paddq`), which 9.12
rejects with `Unsupported vector instruction ... Please use -fllvm`. Floating
point SIMD works on both and performs identically.

### Broad phase and compiled queries

A single SIMD archetype is not a world. `Dynamecs.BroadPhase` adds the missing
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

### Every scenario, measured

The current state of the multi-scenario suite. Each variant ran in its own
process, CPU-pinned, machine load checked; full methodology and the Rust side
are in the `ecs-comparison` repository's `results/RESULTS.md`.

| scenario | dynamecs | hecs | ratio |
|---|---|---|---|
| shapes-f32x2 | **0.127** | 0.481 | 3.8x faster |
| shapes-f32x4 | **0.249** | 1.015 | 4.1x faster |
| shapes-f32x8 | **0.686** | 1.265 | 1.8x faster |
| sparse-1 | **0.267** | 0.685 | 2.6x faster |
| sparse-10 | **0.155** | 0.493 | 3.2x faster |
| sparse-50 | **0.180** | 0.545 | 3.0x faster |
| sparse-90 | **0.176** | 0.541 | 3.1x faster |
| sparse-100 | **0.176** | 0.532 | 3.0x faster |
| random-access | **5.56** | 14.33 | 2.6x faster |
| lifecycle | **9.17** | 36.60 | 4.0x faster |
| many-archetypes | **0.185** | 0.264 | 1.4x faster |

dynamecs leads every scenario. The margins differ by design, and each one has a
reason:

- **lifecycle (4.0x)** — hecs moves entities between archetypes on every
  despawn and respawn; a sparse set just flips a slot.
- **bulk shapes (1.8–4.1x)** — hand-written `addps` against hecs' scalar loop.
  GHC will not vectorise on its own (see the codegen section above), so this is
  the entire reason the SIMD storages exist.
- **sparse hit rates (2.6–3.2x)** — the broad phase plus a compiled query plan,
  so the query cost does not scale with archetype count or rebuild per frame.
- **random-access (2.6x)** — `entity -> slot` is two dependent reads;
  `entity -> archetype -> offset` is more.
- **many-archetypes (1.4x)** — with the plan compiled once and 8 archetypes,
  both designs do nearly the same memory work. Read this row as "tied within
  noise", not as a win.

#### Single-entity access is latency, and there are two ways to pay it

`random-access` is the weakest row above, and the interesting part is why:
`5.56 ns/lookup` against `0.73` for a bare array read of the same data. Almost
all of the 4.8 ns difference is not arithmetic — it is that `getComponent` reads
the sparse slot and then, *dependent on that value*, the dense component. Two
dependent random loads per entity, and a loop of them keeps nothing in flight.

There are two honest responses, and the library now offers both:

**If you are reading one entity, keep using `getComponent`.** Nothing can be
overlapped, and 5.56 ns is the price of the indirection.

**If you are reading many, use `getManyInto`.** It resolves every slot in one
pass and every value in a second. Each pass is a chain of *independent* loads, so
the hardware overlaps them; only the second depends on the first, and by then all
the slots are known. Same work, same answers, **1.43 ns/lookup** on 100 000
shuffled ids — 3.5x, and against hecs' 14.33 that widens the gap from 2.6x to
10x.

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
`Generic` (`Dynamecs.Flat`), and `insertMany` is a `FlatComp` loop over it with
no `INLINE` pragma. The *lesson* still stands and is why the numbers are kept:
a polymorphic hot loop can lose an order of magnitude to a missed
specialisation with no change in correctness, so if this function is ever
touched, re-measure rather than trusting the review.

Three things this table is *not* evidence for:

1. **Not against AVX.** dynamecs is limited to 128-bit SSE by the no-LLVM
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

`Dynamecs.SimdLanes.joinSimdRange` runs the vectorised join over a half-open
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
| dynamecs `joinSimdRange` | 0.089 | 2.1x |
| rayon baseline | 0.226 | 0.7x (slower!) |
| shipyard 0.11 `par_iter` | 0.483 | 2.2x |

bevy and dynamecs land at the same 1 M-entity cost. bevy's much larger speedup
is a different regime: at 10 K entities the working set is 80 KB and fits in
per-core L1/L2, so each core gets its own bandwidth. That is why the two numbers
do not contradict each other.

Two caveats on the dynamecs figure:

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

The parallel benchmark in this repo did not catch it either, and that is worth
noting rather than glossing over: 1 M entities over 12 chunks gives a chunk size
of 83,334, which is **even**, and an even number of entities in two lanes is a
whole number of vectors. The bug was hidden by an accidental property of one
configuration.

### One store type: `Dynamecs.Component`

The library historically had six storages with six interfaces — `SparseSet`,
`Arch`, `Arch2`, `ArchN`, `Simd2`, `SoaArch` — and the user had to pick one. That
choice locked a program into it, and making it required knowing how the library
is implemented rather than what the program needs.

`Dynamecs.Component` replaces that with one type:

```haskell
import Dynamecs.Component   -- the store layer: no world, no system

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
world, so they live in `Dynamecs.Component`; a game gets the same effect from
`mapC`'s join form:

```haskell
each (\(Velocity vx vy, Position px py) -> Position (px + vx) (py + vy))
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
#### `Dynamecs.World`: several archetypes, one query

A single pair of stores is only the whole story when the world has one component
set. Real worlds have several, and `Dynamecs.World` makes them queryable as one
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
thing in `Dynamecs.World` and another in `Dynamecs.Focus` would make every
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
| **dynamecs `cmapV laneAdd`** | **0.754** | **2.9x slower** |
| specs 0.20 | 2.433 | 9.3x slower |

The archetype selection costs nothing measurable -- 8 mask tests per query
against 8000 entities -- so dynamecs' 0.754 is the transform, not the query.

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

#### `Dynamecs.Reactive`: callbacks on write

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

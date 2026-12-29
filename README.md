# sml-timewheel

[![CI](https://github.com/sjqtentacles/sml-timewheel/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-timewheel/actions/workflows/ci.yml)

A hierarchical timing wheel in pure Standard ML — the classic data structure
behind kernel and event-loop timer subsystems, here expressed as an immutable
value. Timers carry an arbitrary payload and are scheduled at a delay in
*ticks*; logical time is an `int` counter that moves **only** when the caller
calls `advance`. No FFI, no wall-clock, no external dependencies, and
**deterministic**, byte-identically under both
[MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

## Status

- 93 assertions, green on MLton and Poly/ML.
- Basis library only; no vendored dependencies, builds standalone.
- Pure and deterministic across compilers: no FFI, no wall-clock, no ambient
  randomness, no threads. The same sequence of `schedule` / `advance` /
  `cancel` calls always produces the same fired-payload stream, byte-identical
  across runs, machines, and compilers.

## Install

With [`smlpkg`](https://github.com/diku-dk/smlpkg):

```
smlpkg add github.com/sjqtentacles/sml-timewheel
smlpkg sync
```

Include the MLB from your own:

```
local
  $(SML_LIB)/basis/basis.mlb
  lib/github.com/sjqtentacles/sml-timewheel/... (via smlpkg)
in
  ...
end
```

This brings `structure TimeWheel` into scope.

## Quick start

```sml
(* a four-level wheel: 256 * 64 * 64 * 64 ticks of range *)
val w0 : string TimeWheel.t = TimeWheel.make {wheelSizes = [256, 64, 64, 64]}

(* arm some timers; each schedule returns a fresh id and the new wheel *)
val (idA, w1) = TimeWheel.schedule w0 {delay = 3,   payload = "A"}
val (idB, w2) = TimeWheel.schedule w1 {delay = 3,   payload = "B"}
val (idC, w3) = TimeWheel.schedule w2 {delay = 500, payload = "C"}  (* deep level *)

val n = TimeWheel.pending w3                     (* 3 *)

(* cancel one before it fires *)
val w4 = TimeWheel.cancel w3 idB

(* advance the logical clock; fired payloads come back in fire order *)
val (fired3,  w5) = TimeWheel.advance w4 3        (* ["A"]  (B was cancelled) *)
val (fired500, _) = TimeWheel.advance w5 497      (* ["C"]  (cascaded down)   *)
```

A timer scheduled at `delay = k` fires exactly when the clock reaches tick `k`
— never on tick `k-1`, never on tick `k+1`. Timers whose delay overflows the
lowest wheel live in a higher level and **cascade** down as the lower wheels
complete a rotation, but they still fire on the correct absolute tick.

## API (`signature TIME_WHEEL`)

```sml
(* the timing wheel (abstract); timers carry a payload of type 'a *)
type 'a t
type timerid = int

val make     : {wheelSizes : int list} -> 'a t
val schedule : 'a t -> {delay : int, payload : 'a} -> timerid * 'a t
val advance  : 'a t -> int -> ('a list) * 'a t
val cancel   : 'a t -> timerid -> 'a t
val pending  : 'a t -> int
```

### Conventions

- **Logical time** starts at tick 0 and advances **only** via `advance`. There
  is no ambient clock; `advance w n` moves the clock forward `n` ticks
  (`n >= 0`) and returns every payload fired in those ticks.
- **`make {wheelSizes}`** takes the per-level slot counts, lowest (finest)
  level first. `[256, 64, 64, 64]` is the canonical four-level wheel. Every
  size must be `>= 2` and the list non-empty, else `Domain` is raised. The
  product of all sizes but the last must not exceed 2^31 - 1 (`Domain`).
- **`schedule`** arms a timer `delay` ticks from *now* (the current tick).
  `delay` must be `>= 1` (`Domain` otherwise). The clock and every deadline
  stop at tick 2^31 - 1 on both compilers; going past it is `Domain`. Ids are assigned in strictly
  increasing order and never reused, even after cancellation.
- **Fire order** is fully deterministic: ticks fire in increasing order, and
  multiple timers due on the *same* tick fire in **insertion order** (the order
  they were scheduled), regardless of which wheel level they transited.
- **`cancel`** disarms a still-pending timer; cancelling an unknown,
  already-fired, or already-cancelled id is a no-op that leaves the wheel
  unchanged.
- **`pending`** is the number of armed timers (scheduled, not yet fired or
  cancelled).

## How it works

Each timer is reduced to a single absolute deadline tick. The wheel keeps the
current tick `now` plus a stack of levels: level `i` has `size_i` slots, each
covering `g_i` ticks, with `g_0 = 1` and `g_(i+1) = g_i * size_i`. A timer at
absolute deadline `d` lives in the lowest level whose span still covers
`d - now`, in slot `(d div g_i) mod size_i` — the bottom wheel at single-tick
resolution for the near future, coarser wheels for the far future. Advancing a
tick cascades any higher level that has just rolled over (re-placing its due
slot relative to the new `now`, which pushes those timers into lower levels)
and then fires the bottom slot. Slots are kept in scheduling order, so
same-tick firing is deterministic.

## Build & test

```
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make example     # build + run examples/demo.sml
make clean
```

Both compilers run the same strict-TDD suite (93 assertions): exact-tick
firing (a delay-`k` timer fires on tick `k` and not before/after), the
single-`advance` stream matching tick-by-tick stepping, multi-level cascading
to the correct absolute tick (including delays reaching the third wheel and
schedules taken from a non-zero base tick), deterministic insertion-order
firing within a tick (including timers that reach the same tick through
different levels), cancellation before firing (across levels and before a deep
cascade), no-op cancellation of unknown/spent/double ids, and accurate
`pending` accounting throughout. `Domain` is raised for an empty/too-small
`wheelSizes`, a `delay < 1`, or a negative `advance`.

## Example

`make example` schedules five string-payload timers (some spanning wheel
levels) on a small `[8, 8]` wheel, cancels one, and advances the clock,
printing the deterministic fire stream (byte-identical under MLton and
Poly/ML):

```
=== sml-timewheel demo ========================================

Wheel: hierarchical, sizes [8, 8] (level 0 = 8 ticks, then x8).

Scheduled 5 timers; pending = 5

Cancelled C (delay 5); pending = 4

Advancing tick-by-tick (only ticks that fire something shown):
  tick 3: fires [A (delay 3), B (delay 3, same tick as A)]  (pending now 2)
  tick 10: fires [D (delay 10, cascades down)]  (pending now 1)
  tick 20: fires [E (delay 20, cascades down)]  (pending now 0)

One advance of 20 ticks fires, in order:
  [A (delay 3), B (delay 3, same tick as A), D (delay 10, cascades down), E (delay 20, cascades down)]

===============================================================
```

### Poly/ML note

CI builds Poly/ML 5.9.1 from source rather than using the Ubuntu package
(Poly/ML 5.7.1), whose X86 code generator can crash on some inputs. See
`.github/workflows/ci.yml`.

## License

MIT — see [LICENSE](LICENSE).

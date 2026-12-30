(* timewheel.sig

   A hierarchical timing wheel as a pure value. A timing wheel is the classic
   data structure behind timer subsystems (kernels, network stacks, event
   loops): instead of a sorted heap of deadlines it keeps an array of "buckets"
   indexed by the low bits of the deadline, so scheduling and firing are O(1)
   amortised. Stacking several wheels of increasing granularity (a
   *hierarchical* timing wheel) lets a single structure cover a large range of
   delays without an enormous bottom wheel: as the lowest wheel completes a
   full rotation it *cascades* the next slot of the wheel above it down into the
   lower wheels.

   Here the whole thing is an immutable Basis-library value. There is no
   wall-clock and no ambient time source: logical time is an `int` tick counter
   that only ever moves when the caller calls `advance`. Every operation is a
   pure function of the wheel and its arguments, so a given sequence of
   `schedule` / `advance` / `cancel` calls produces byte-identical results
   under MLton and Poly/ML, across runs and machines. There is no FFI, no
   randomness, and no threads.

   Model
   -----
     - Logical time starts at tick 0. `advance w n` moves the clock forward by
       `n` ticks (n >= 0), one tick at a time, firing every timer whose
       absolute deadline falls in the ticks crossed.
     - `schedule w {delay, payload}` arms a timer that fires `delay` ticks from
       *now* (the current tick). `delay` must be >= 1; a delay of `d` means the
       timer fires on the tick reached after advancing `d` more ticks. Each
       schedule returns a fresh `timerid` (a strictly increasing `int`) and the
       updated wheel.
     - `cancel w id` disarms the timer with the given id if it has not yet
       fired; firing or cancelling an unknown/spent id is a no-op.
     - Within a single fired tick, payloads come out in *insertion order* (the
       order the timers were scheduled), and ticks fire in increasing order, so
       the payload list from one `advance` call is fully deterministic. *)

signature TIME_WHEEL =
sig
  (* A timing wheel whose armed timers carry a payload of type 'a. Abstract:
     build it with `make` and evolve it with `schedule` / `advance` / `cancel`. *)
  type 'a t

  (* Stable identifier for a scheduled timer, handed back by `schedule` and
     accepted by `cancel`. Ids are assigned in strictly increasing order. *)
  type timerid = int

  (* `make {wheelSizes}` builds an empty wheel from the per-level slot counts,
     lowest (finest) level first. For example `{wheelSizes = [256, 64, 64, 64]}`
     is the canonical four-level wheel covering 256*64*64*64 ticks. Every size
     must be >= 2 and the list must be non-empty (otherwise `Domain` is
     raised), and the product of all sizes but the last, the width in ticks of
     one top-level slot, must not exceed 2^31 - 1 (`Domain` otherwise). The
     clock starts at tick 0 with no timers armed. *)
  val make : {wheelSizes : int list} -> 'a t

  (* `schedule w {delay, payload}` arms a new timer that fires `delay` ticks
     from the current tick, carrying `payload`. `delay` must be >= 1 (`Domain`
     otherwise), and the resulting deadline must not pass tick 2^31 - 1, the
     last tick the clock can reach on either compiler (`Domain` otherwise).
     Returns the new timer's id together with the updated wheel. *)
  val schedule : 'a t -> {delay : int, payload : 'a} -> timerid * 'a t

  (* `advance w n` moves the clock forward by `n` ticks (n >= 0, and not
     past tick 2^31 - 1; `Domain` otherwise). Returns the payloads of every timer that fired during those
     ticks, in fire order (increasing tick, and insertion order within a tick),
     paired with the updated wheel. *)
  val advance : 'a t -> int -> ('a list) * 'a t

  (* `cancel w id` disarms the timer `id` if it is still pending. Cancelling an
     unknown, already-fired, or already-cancelled id leaves the wheel
     unchanged. *)
  val cancel : 'a t -> timerid -> 'a t

  (* The number of timers currently armed (scheduled, not yet fired or
     cancelled). *)
  val pending : 'a t -> int
end

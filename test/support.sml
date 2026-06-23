(* support.sml -- shared helpers for the sml-timewheel tests.

   Timer payloads in the suites are plain `int`s, so fired-payload comparisons
   use the harness's structural `checkIntList`: there is no floating point
   anywhere in this library. The helpers here only build a couple of fixed
   wheels and a few thin wrappers that several suites reuse, keeping the
   per-suite files focused on the assertions. *)

structure Support =
struct
  structure W = TimeWheel

  (* The canonical four-level wheel from the docs: 256 * 64 * 64 * 64 ticks. *)
  fun bigWheel () : int W.t = W.make {wheelSizes = [256, 64, 64, 64]}

  (* A deliberately tiny multi-level wheel so cascade boundaries are easy to
     hit by hand: level 0 has 4 slots, level 1 has 4 slots (range 16 ticks). *)
  fun tinyWheel () : int W.t = W.make {wheelSizes = [4, 4]}

  (* Schedule one timer, discarding the id, returning just the wheel. *)
  fun arm w delay payload =
    let val (_, w') = W.schedule w {delay = delay, payload = payload}
    in w' end

  (* Schedule a timer keeping both the id and the wheel. *)
  fun armId w delay payload = W.schedule w {delay = delay, payload = payload}

  (* Advance one tick at a time `n` times, concatenating the payloads fired on
     each individual tick in order. This must agree with a single `advance w n`
     for the wheel to be correct, and several suites assert exactly that. *)
  fun stepBy w n =
    let
      fun go (w, 0, acc) = (List.concat (List.rev acc), w)
        | go (w, k, acc) =
            let val (fired, w') = W.advance w 1
            in go (w', k - 1, fired :: acc) end
    in
      if n < 0 then raise Domain else go (w, n, [])
    end
end

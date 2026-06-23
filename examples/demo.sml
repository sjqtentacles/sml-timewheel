(* demo.sml

   A tour of `sml-timewheel`: builds a hierarchical timing wheel, schedules a
   handful of timers carrying string payloads at assorted delays (some spanning
   multiple wheel levels), then advances the logical clock and prints what
   fires on each tick. It also shows cancellation and the live pending count.

   Everything is a pure function of the schedule history -- there is no
   wall-clock, no randomness, and time moves only via `advance` -- so the
   output is byte-identical under MLton and Poly/ML.

   Build and run with `make example`. *)

structure W = TimeWheel

fun line s = print (s ^ "\n")
fun payloads xs = "[" ^ String.concatWith ", " xs ^ "]"

val () = line "=== sml-timewheel demo ========================================"
val () = line ""
val () = line "Wheel: hierarchical, sizes [8, 8] (level 0 = 8 ticks, then x8)."
val () = line ""

(* A small two-level wheel so cascades are easy to see: level 0 covers delays
   1..8 at single-tick resolution, level 1 the next 8*8 = 64 ticks. *)
val w0 : string W.t = W.make {wheelSizes = [8, 8]}

(* Schedule five timers at assorted delays. Delays > 8 live in level 1 first
   and cascade down. The two delay-3 timers fire on the same tick, in the order
   they were scheduled. *)
val (idA, w1) = W.schedule w0 {delay = 3,  payload = "A (delay 3)"}
val (idB, w2) = W.schedule w1 {delay = 3,  payload = "B (delay 3, same tick as A)"}
val (idC, w3) = W.schedule w2 {delay = 5,  payload = "C (delay 5)"}
val (idD, w4) = W.schedule w3 {delay = 10, payload = "D (delay 10, cascades down)"}
val (idE, w5) = W.schedule w4 {delay = 20, payload = "E (delay 20, cascades down)"}

val () = line ("Scheduled 5 timers; pending = "
               ^ Int.toString (W.pending w5))
val () = line ""

(* Cancel timer C before it ever fires. *)
val w6 = W.cancel w5 idC
val () = line ("Cancelled C (delay 5); pending = "
               ^ Int.toString (W.pending w6))
val () = line ""

(* Advance one tick at a time up to tick 20, printing each tick's payloads. *)
val () = line "Advancing tick-by-tick (only ticks that fire something shown):"
fun runTo (w, tick, stop) =
  if tick > stop then ()
  else
    let val (fired, w') = W.advance w 1
    in
      ( if List.null fired then ()
        else line ("  tick " ^ Int.toString tick ^ ": fires "
                   ^ payloads fired ^ "  (pending now "
                   ^ Int.toString (W.pending w') ^ ")")
      ; runTo (w', tick + 1, stop) )
    end
val () = runTo (w6, 1, 20)
val () = line ""

(* The same schedule, fired in a single advance, yields the same stream. *)
val (allFired, _) = W.advance w6 20
val () = line ("One advance of 20 ticks fires, in order:")
val () = line ("  " ^ payloads allFired)
val () = line ""
val () = line "==============================================================="

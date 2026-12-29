(* test_basic.sml -- empty wheel, scheduling, pending counts, exact-tick
   firing, and the single-advance-vs-tick-by-tick equivalence.

   The central property of a timing wheel: a timer scheduled at delay k fires
   exactly when the clock reaches tick k -- not before, not after. *)

structure BasicTests =
struct
  open Support
  structure W = TimeWheel

  fun run () =
    let
      val () = Harness.section "empty wheel"
      val () = Harness.checkInt "fresh wheel has 0 pending"
                 (0, W.pending (bigWheel ()))
      val () = Harness.checkIntList "advancing an empty wheel fires nothing"
                 ([], #1 (W.advance (bigWheel ()) 100))
      val () = Harness.checkInt "advancing empty wheel keeps 0 pending"
                 (0, W.pending (#2 (W.advance (bigWheel ()) 100)))

      val () = Harness.section "schedule bumps pending and yields fresh ids"
      val w0 = bigWheel ()
      val (id1, w1) = armId w0 10 111
      val (id2, w2) = armId w1 20 222
      val (id3, w3) = armId w2 30 333
      val () = Harness.checkBool "ids are distinct (1<>2)" (true, id1 <> id2)
      val () = Harness.checkBool "ids are distinct (2<>3)" (true, id2 <> id3)
      val () = Harness.checkBool "ids strictly increase" (true, id1 < id2 andalso id2 < id3)
      val () = Harness.checkInt "three armed -> pending 3" (3, W.pending w3)

      val () = Harness.section "a timer fires exactly at its delay tick"
      (* Schedule at delay 5; advancing 4 ticks must NOT fire it. *)
      val wa = arm (bigWheel ()) 5 42
      val (firedAt4, wa4) = W.advance wa 4
      val () = Harness.checkIntList "delay 5, advance 4 -> nothing yet" ([], firedAt4)
      val () = Harness.checkInt "still pending after 4 ticks" (1, W.pending wa4)
      (* the 5th tick fires it *)
      val (firedAt5, wa5) = W.advance wa4 1
      val () = Harness.checkIntList "the 5th tick fires it" ([42], firedAt5)
      val () = Harness.checkInt "nothing pending after it fires" (0, W.pending wa5)
      (* and it never fires again *)
      val () = Harness.checkIntList "fired timer does not re-fire"
                 ([], #1 (W.advance wa5 100))

      val () = Harness.section "exact-tick firing in one big advance"
      (* delay 5: advancing exactly 5 in a single call fires it. *)
      val (firedBig, _) = W.advance (arm (bigWheel ()) 5 42) 5
      val () = Harness.checkIntList "delay 5, single advance 5 fires" ([42], firedBig)
      (* advancing 4 in one call does not. *)
      val () = Harness.checkIntList "delay 5, single advance 4 does not fire"
                 ([], #1 (W.advance (arm (bigWheel ()) 5 42) 4))

      val () = Harness.section "delay 1 fires on the very next tick"
      val () = Harness.checkIntList "delay 1, advance 1 fires"
                 ([7], #1 (W.advance (arm (bigWheel ()) 1 7) 1))

      val () = Harness.section "stepping tick-by-tick = one big advance"
      (* Arm several timers at assorted delays, then check that firing one tick
         at a time concatenates to the same payload stream as a single advance
         spanning them all. *)
      val wm =
        arm (arm (arm (arm (bigWheel ()) 3 30) 1 10) 7 70) 5 50
      val (allAtOnce, _) = W.advance wm 8
      val (oneByOne, _) = stepBy wm 8
      val () = Harness.checkIntList "single advance fires in tick order"
                 ([10, 30, 50, 70], allAtOnce)
      val () = Harness.checkIntList "tick-by-tick matches single advance"
                 (allAtOnce, oneByOne)

      val () = Harness.section "advancing 0 ticks is a no-op"
      val wz = arm (bigWheel ()) 3 99
      val (firedZero, wz') = W.advance wz 0
      val () = Harness.checkIntList "advance 0 fires nothing" ([], firedZero)
      val () = Harness.checkInt "advance 0 preserves pending" (1, W.pending wz')

      val () = Harness.section "pending decreases as timers fire across ticks"
      val wp = arm (arm (arm (bigWheel ()) 2 1) 4 2) 6 3
      val (_, wp2) = W.advance wp 2
      val () = Harness.checkInt "after tick 2, two remain" (2, W.pending wp2)
      val (_, wp4) = W.advance wp2 2
      val () = Harness.checkInt "after tick 4, one remains" (1, W.pending wp4)
      val (_, wp6) = W.advance wp4 2
      val () = Harness.checkInt "after tick 6, none remain" (0, W.pending wp6)

      val () = Harness.section "domain errors"
      val () = Harness.checkRaises "make with empty wheelSizes raises"
                 (fn () => W.make {wheelSizes = []})
      val () = Harness.checkRaises "make with a size < 2 raises"
                 (fn () => W.make {wheelSizes = [256, 1]})
      val () = Harness.checkRaises "schedule with delay 0 raises"
                 (fn () => W.schedule (bigWheel ()) {delay = 0, payload = 1})
      val () = Harness.checkRaises "schedule with negative delay raises"
                 (fn () => W.schedule (bigWheel ()) {delay = ~3, payload = 1})
      val () = Harness.checkRaises "advance by a negative amount raises"
                 (fn () => W.advance (bigWheel ()) (~1))

      val () = Harness.section "range limits are Domain, never Overflow"
      fun outcome f = (ignore (f ()); "ok")
        handle Domain => "Domain" | Overflow => "Overflow" | _ => "other"
      fun mk sizes () : int W.t = W.make {wheelSizes = sizes}
      val () = Harness.checkString "[256,256,256,256] builds"
                 ("ok", outcome (mk [256, 256, 256, 256]))
      val () = Harness.checkIntList "and holds a top-level timer"
                 ([], #1 (W.advance (arm (mk [256, 256, 256, 256] ()) 16777217 1) 300))
      val () = Harness.checkString "[256,256,256,256,2] is too wide"
                 ("Domain", outcome (mk [256, 256, 256, 256, 2]))
      val () = Harness.checkString "top slot of 2^30 ticks builds"
                 ("ok", outcome (mk (List.tabulate (31, fn _ => 2))))
      val () = Harness.checkString "top slot of 2^31 ticks does not"
                 ("Domain", outcome (mk (List.tabulate (32, fn _ => 2))))
      val maxTick = 2147483647
      val (_, w1) = W.advance (bigWheel ()) 1
      fun sched w d () = W.schedule w {delay = d, payload = 1}
      val () = Harness.checkString "deadline on the last tick"
                 ("ok", outcome (sched (bigWheel ()) maxTick))
      val () = Harness.checkString "same, from tick 1"
                 ("ok", outcome (sched w1 (maxTick - 1)))
      val () = Harness.checkString "deadline past the last tick"
                 ("Domain", outcome (sched w1 maxTick))
      val () = Harness.checkString "delay Int.maxInt from tick 1"
                 ("Domain", outcome (sched w1 (Option.getOpt (Int.maxInt, maxTick))))
      val () = Harness.checkString "advance past the last tick"
                 ("Domain", outcome (fn () => W.advance w1 maxTick))
    in
      ()
    end
end

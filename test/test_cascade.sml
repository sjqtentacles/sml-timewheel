(* test_cascade.sml -- multi-level firing, cascading from higher wheels down to
   lower ones, and deterministic insertion-order within a single tick.

   A timer whose delay does not fit in the lowest wheel lands in a higher
   level; as the lower wheel completes a rotation the higher level cascades its
   timers down. Regardless of which level a timer transits, it must fire at the
   correct *absolute* tick, identically to one that lived in the bottom wheel
   the whole time. *)

structure CascadeTests =
struct
  open Support
  structure W = TimeWheel

  fun run () =
    let
      val () = Harness.section "delays that exceed the lowest wheel cascade"
      (* tinyWheel: level 0 has 4 slots (delays 1..4 live there), level 1 has 4
         slots covering the next 4*4 = 16 ticks. A delay of 7 must live in the
         higher level first, cascade down, and still fire on tick 7. *)
      val () = Harness.checkIntList "tiny wheel, delay 7 fires on tick 7"
                 ([700], #1 (W.advance (arm (tinyWheel ()) 7 700) 7))
      val () = Harness.checkIntList "tiny wheel, delay 7, advance 6 fires nothing"
                 ([], #1 (W.advance (arm (tinyWheel ()) 7 700) 6))

      val () = Harness.section "cascade preserves exact absolute tick (tick-by-tick)"
      (* Arm delays spanning both levels, fire one tick at a time, and confirm
         each fires on exactly its delay tick. *)
      val wt = arm (arm (arm (arm (tinyWheel ()) 1 1) 4 4) 5 5) 13 13
      (* Step through 13 ticks collecting per-tick payloads. *)
      val (t1, w1) = W.advance wt 1
      val () = Harness.checkIntList "tick 1 fires delay-1 timer" ([1], t1)
      val (t2, w2) = W.advance w1 1
      val () = Harness.checkIntList "tick 2 fires nothing" ([], t2)
      val (t3, w3) = W.advance w2 1
      val () = Harness.checkIntList "tick 3 fires nothing" ([], t3)
      val (t4, w4) = W.advance w3 1
      val () = Harness.checkIntList "tick 4 fires delay-4 timer" ([4], t4)
      val (t5, w5) = W.advance w4 1
      val () = Harness.checkIntList "tick 5 fires the cascaded delay-5 timer" ([5], t5)
      val (firedTo12, w12) = stepBy w5 7  (* ticks 6..12 *)
      val () = Harness.checkIntList "ticks 6..12 fire nothing" ([], firedTo12)
      val (t13, _) = W.advance w12 1
      val () = Harness.checkIntList "tick 13 fires the deep delay-13 timer" ([13], t13)

      val () = Harness.section "big wheel: cross-level delays fire at absolute tick"
      (* 256 in the canonical wheel is exactly the first cascade boundary. *)
      val () = Harness.checkIntList "delay 256 fires on tick 256"
                 ([256], #1 (W.advance (arm (bigWheel ()) 256 256) 256))
      val () = Harness.checkIntList "delay 256, advance 255 fires nothing"
                 ([], #1 (W.advance (arm (bigWheel ()) 256 256) 255))
      val () = Harness.checkIntList "delay 257 fires on tick 257"
                 ([257], #1 (W.advance (arm (bigWheel ()) 257 257) 257))
      (* A delay reaching into the third level (256*64 = 16384). *)
      val () = Harness.checkIntList "delay 16384 fires on tick 16384"
                 ([16384], #1 (W.advance (arm (bigWheel ()) 16384 16384) 16384))
      val () = Harness.checkIntList "delay 16384, advance 16383 fires nothing"
                 ([], #1 (W.advance (arm (bigWheel ()) 16384 16384) 16383))

      val () = Harness.section "schedule after advancing uses the current tick as base"
      (* Advance 100, then schedule delay 10: must fire at absolute tick 110,
         i.e. 10 ticks after the schedule. *)
      val (_, base) = W.advance (bigWheel ()) 100
      val later = arm base 10 555
      val () = Harness.checkIntList "delay 10 from tick 100, advance 9 fires nothing"
                 ([], #1 (W.advance later 9))
      val () = Harness.checkIntList "delay 10 from tick 100, advance 10 fires"
                 ([555], #1 (W.advance later 10))
      (* schedule a cross-level delay from a non-zero base, too. *)
      val (_, base2) = W.advance (bigWheel ()) 300
      val later2 = arm base2 500 999  (* absolute tick 800, crosses 512 boundary *)
      val () = Harness.checkIntList "cross-level delay from tick 300, advance 499 -> nothing"
                 ([], #1 (W.advance later2 499))
      val () = Harness.checkIntList "cross-level delay from tick 300, advance 500 fires"
                 ([999], #1 (W.advance later2 500))

      val () = Harness.section "same-tick firing is in insertion order"
      (* Three timers all at delay 5: fire-order must match schedule order. *)
      val wsame = arm (arm (arm (bigWheel ()) 5 1) 5 2) 5 3
      val () = Harness.checkIntList "same delay -> insertion order [1,2,3]"
                 ([1, 2, 3], #1 (W.advance wsame 5))
      (* Insertion order holds even when armed in a quirky payload order. *)
      val wsame2 = arm (arm (arm (bigWheel ()) 5 30) 5 10) 5 20
      val () = Harness.checkIntList "insertion order, not payload order"
                 ([30, 10, 20], #1 (W.advance wsame2 5))

      val () = Harness.section "mixed levels firing on the same tick keep insertion order"
      (* Build two timers that both resolve to tick 256 but enter through
         different levels (one armed at tick 0 with delay 256, one armed at
         tick 192 with delay 64). The earlier-inserted one must come first. *)
      val first256 = arm (bigWheel ()) 256 1000          (* armed at tick 0   *)
      val (_, at192) = W.advance first256 192
      val both = arm at192 64 2000                       (* also absolute 256 *)
      val () = Harness.checkIntList "two paths to tick 256, advance 64 fires both in order"
                 ([1000, 2000], #1 (W.advance both 64))

      val () = Harness.section "interleaved schedule/advance stays correct"
      (* Arm delay 10, advance 3, arm delay 4 (absolute 7), advance to fire. *)
      val a0 = arm (bigWheel ()) 10 111         (* absolute 10 *)
      val (_, a3) = W.advance a0 3
      val a3b = arm a3 4 222                     (* absolute 7  *)
      val (f1, a7) = W.advance a3b 4             (* now at tick 7 *)
      val () = Harness.checkIntList "absolute-7 timer fires at tick 7" ([222], f1)
      val (f2, _) = W.advance a7 3               (* now at tick 10 *)
      val () = Harness.checkIntList "absolute-10 timer fires at tick 10" ([111], f2)

      val () = Harness.section "a long single advance fires every crossed tick in order"
      val wlong = arm (arm (arm (arm (bigWheel ()) 300 3) 5 1) 70 2) 1000 4
      val (firedLong, wlong') = W.advance wlong 1000
      val () = Harness.checkIntList "all four fire in absolute-tick order"
                 ([1, 2, 3, 4], firedLong)
      val () = Harness.checkInt "nothing left pending after the long advance"
                 (0, W.pending wlong')

      val () = Harness.section "one-level wheel: delays past one rotation wait their turn"
      val one : int W.t = W.make {wheelSizes = [4]}
      val o5 = arm one 5 55
      val (f1, o5a) = W.advance o5 1
      val () = Harness.checkIntList "delay 5 on [4], advance 1 -> nothing" ([], f1)
      val () = Harness.checkInt "still pending" (1, W.pending o5a)
      val () = Harness.checkIntList "delay 5 on [4], advance 4 -> nothing"
                 ([], #1 (W.advance o5 4))
      val (f5, o5b) = W.advance o5a 4
      val () = Harness.checkIntList "delay 5 on [4], tick 5 fires" ([55], f5)
      val () = Harness.checkInt "none left" (0, W.pending o5b)
      val () = Harness.checkIntList "delay equal to the size fires on tick 4"
                 ([44], #1 (W.advance (arm one 4 44) 4))
      val () = Harness.checkIntList "delay equal to the size, advance 3 -> nothing"
                 ([], #1 (W.advance (arm one 4 44) 3))
      (* Three timers share slot 1; each fires on its own rotation. *)
      val shared = arm (arm (arm (arm one 9 9) 1 1) 5 5) 9 90
      val () = Harness.checkIntList "shared slot fires by deadline, then insertion"
                 ([1, 5, 9, 90], #1 (W.advance shared 9))
      val () = Harness.checkInt "shared slot after one rotation"
                 (3, W.pending (#2 (W.advance shared 4)))
      val (late, sharedL) = W.schedule shared {delay = 13, payload = 13}
      val () = Harness.checkIntList "a waiting timer can still be cancelled"
                 ([5, 9, 90],
                  #1 (W.advance (W.cancel (#2 (W.advance sharedL 1)) late) 13))
    in
      ()
    end
end

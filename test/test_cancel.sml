(* test_cancel.sml -- cancelling timers before they fire, and the no-op
   behaviour for unknown / spent / double cancellations.

   Cancelling a pending timer must keep its payload out of every future
   `advance`, decrement `pending`, and leave its neighbours untouched -- even
   when the cancelled timer lives in a higher wheel that has not yet cascaded. *)

structure CancelTests =
struct
  open Support
  structure W = TimeWheel

  fun run () =
    let
      val () = Harness.section "cancel before firing suppresses the payload"
      val w0 = bigWheel ()
      val (id, w1) = armId w0 5 42
      val () = Harness.checkInt "armed -> pending 1" (1, W.pending w1)
      val w2 = W.cancel w1 id
      val () = Harness.checkInt "cancelled -> pending 0" (0, W.pending w2)
      val () = Harness.checkIntList "cancelled timer never fires"
                 ([], #1 (W.advance w2 100))

      val () = Harness.section "cancel one of several leaves the rest intact"
      val (idA, wa) = armId (bigWheel ()) 5 1
      val (idB, wb) = armId wa 5 2
      val (idC, wc) = armId wb 5 3
      val wbCancelled = W.cancel wc idB
      val () = Harness.checkInt "two remain after cancelling the middle"
                 (2, W.pending wbCancelled)
      val () = Harness.checkIntList "cancelled one is gone, order preserved"
                 ([1, 3], #1 (W.advance wbCancelled 5))

      val () = Harness.section "cancel across distinct ticks"
      val (i1, c1) = armId (bigWheel ()) 2 10
      val (i2, c2) = armId c1 4 20
      val (i3, c3) = armId c2 6 30
      val cCancel = W.cancel c3 i2
      val () = Harness.checkIntList "advancing fires only the uncancelled ticks"
                 ([10, 30], #1 (W.advance cCancel 6))

      val () = Harness.section "cancel a timer living in a higher wheel level"
      (* delay 7 in the tiny wheel lives above level 0; cancel must still work
         before any cascade brings it down. *)
      val (idHi, whi) = armId (tinyWheel ()) 7 700
      val whiCancel = W.cancel whi idHi
      val () = Harness.checkInt "high-level cancel -> pending 0" (0, W.pending whiCancel)
      val () = Harness.checkIntList "high-level cancelled timer never fires"
                 ([], #1 (W.advance whiCancel 16))

      val () = Harness.section "cancel a deep big-wheel timer before it cascades"
      val (idDeep, wdeep) = armId (bigWheel ()) 16384 9
      val (_, wdeepMid) = W.advance wdeep 1000     (* still far from firing *)
      val wdeepCancel = W.cancel wdeepMid idDeep
      val () = Harness.checkInt "deep cancel -> pending 0" (0, W.pending wdeepCancel)
      val () = Harness.checkIntList "deep cancelled timer never fires"
                 ([], #1 (W.advance wdeepCancel 20000))

      val () = Harness.section "cancel is a no-op for unknown / spent / repeated ids"
      val (idX, wx) = armId (bigWheel ()) 3 5
      val () = Harness.checkInt "unknown id leaves pending unchanged"
                 (1, W.pending (W.cancel wx 999999))
      (* double cancel: second cancel changes nothing *)
      val wxOnce = W.cancel wx idX
      val wxTwice = W.cancel wxOnce idX
      val () = Harness.checkInt "double cancel still pending 0" (0, W.pending wxTwice)
      val () = Harness.checkIntList "double-cancelled timer still never fires"
                 ([], #1 (W.advance wxTwice 10))
      (* cancel after firing is a no-op *)
      val (idF, wf) = armId (bigWheel ()) 2 8
      val (_, wfFired) = W.advance wf 2
      val () = Harness.checkInt "after firing, pending 0" (0, W.pending wfFired)
      val wfCancel = W.cancel wfFired idF
      val () = Harness.checkInt "cancel after fire -> still 0 pending" (0, W.pending wfCancel)

      val () = Harness.section "cancel then re-schedule the same payload"
      val (idR, wr) = armId (bigWheel ()) 5 100
      val wrCancel = W.cancel wr idR
      val (idR2, wr2) = armId wrCancel 8 100
      val () = Harness.checkBool "re-scheduled id differs from cancelled id"
                 (true, idR2 <> idR)
      val () = Harness.checkIntList "advance 5 fires nothing (old delay cancelled)"
                 ([], #1 (W.advance wr2 5))
      val () = Harness.checkIntList "advance 8 fires the re-scheduled timer"
                 ([100], #1 (W.advance wr2 8))
    in
      ()
    end
end

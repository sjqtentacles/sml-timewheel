(* test_properties.sml -- property-based checks (sml-check, seed 0wx1) that
   the wheel's `schedule`/`advance`/`cancel` behaviour agrees with a naive
   (id, absolute-expiry) reference over randomly generated scripts, not just
   the fixed hand-picked scenarios in the other suites. *)

structure PropertyTests =
struct
  structure W = TimeWheel

  val seed : Check.seed = 0wx1

  (* A script step: schedule a new timer, or advance the clock. Delays and
     advances are kept comfortably inside the wheel's total span (8*8*8=512
     ticks for the wheel used below) so no timer's distance-from-now ever
     approaches a full top-level rotation. *)
  datatype step = Sched of int * int | Adv of int

  val genDelay = Check.choose (1, 80)
  val genPayload = Check.choose (0, 999)
  val genAdvance = Check.choose (0, 20)
  val genStep =
    Check.oneof
      [ Check.map Sched (Check.tuple2 (genDelay, genPayload))
      , Check.map Adv genAdvance ]
  val genSteps = Check.listOf genStep

  fun showStep (Sched (d, p)) = "Sched(" ^ Int.toString d ^ "," ^ Int.toString p ^ ")"
    | showStep (Adv n) = "Adv(" ^ Int.toString n ^ ")"
  fun showSteps steps = "[" ^ String.concatWith ";" (List.map showStep steps) ^ "]"

  fun freshWheel () : int W.t = W.make {wheelSizes = [8, 8, 8]}

  (* Run a script against the real wheel, collecting the fired-payload list
     from every Adv step (in script order). *)
  fun runWheel steps =
    let
      fun go ([], w, acc) = List.rev acc
        | go (Sched (d, p) :: rest, w, acc) =
            let val (_, w') = W.schedule w {delay = d, payload = p}
            in go (rest, w', acc) end
        | go (Adv n :: rest, w, acc) =
            let val (fired, w') = W.advance w n
            in go (rest, w', fired :: acc) end
    in
      go (steps, freshWheel (), [])
    end

  (* A naive reference: a flat list of (absolute expiry, insertion seq,
     payload) triples; Adv filters out everything now due, sorted by
     (expiry, seq) so ties break in scheduling order -- exactly the
     documented firing rule. *)
  fun insSort cmp xs =
    let
      fun ins (x, []) = [x]
        | ins (x, y :: ys) = if cmp (x, y) then x :: y :: ys else y :: ins (x, ys)
    in
      List.foldl ins [] xs
    end

  fun runNaive steps =
    let
      fun go ([], now, items, nextSeq, acc) = List.rev acc
        | go (Sched (d, p) :: rest, now, items, nextSeq, acc) =
            go (rest, now, (now + d, nextSeq, p) :: items, nextSeq + 1, acc)
        | go (Adv n :: rest, now, items, nextSeq, acc) =
            let
              val now' = now + n
              val (due, remaining) =
                List.partition (fn (expiry, _, _) => expiry <= now') items
              val sorted =
                insSort (fn ((e1, s1, _), (e2, s2, _)) =>
                           e1 < e2 orelse (e1 = e2 andalso s1 < s2))
                        due
              val payloads = List.map (fn (_, _, p) => p) sorted
            in
              go (rest, now', remaining, nextSeq, payloads :: acc)
            end
    in
      go (steps, 0, [], 0, [])
    end

  fun run () =
    let
      val () = Harness.section "properties: schedule/advance vs a naive reference"

      val () =
        Harness.check
          "prop: advance fires exactly the items due, matching a naive reference"
          (case Check.quickCheck
                  (Check.forAll genSteps showSteps (fn steps => runWheel steps = runNaive steps)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () = Harness.section "properties: cancel"

      (* Cancelling one pending timer removes exactly its payload from what
         later fires; everything else is unaffected. *)
      val genItems = Check.nonEmptyListOf (Check.tuple2 (genDelay, genPayload))
      val genItemsAndIdx =
        Check.bind genItems
          (fn items => Check.map (fn i => (items, i)) (Check.choose (0, length items - 1)))
      fun showItemsAndIdx (items, i) =
        "items=[" ^ String.concatWith ","
                      (List.map (fn (d, p) => "(" ^ Int.toString d ^ "," ^ Int.toString p ^ ")") items)
        ^ "] cancelIdx=" ^ Int.toString i

      val () =
        Harness.check
          "prop: cancelling a pending timer removes exactly it from what fires"
          (case Check.quickCheck
                  (Check.forAll genItemsAndIdx showItemsAndIdx
                     (fn (items, cancelIdx) =>
                        let
                          val indexed =
                            ListPair.zip (List.tabulate (length items, fn i => i), items)
                          val (ids, w) =
                            List.foldl
                              (fn ((_, (d, p)), (ids, w)) =>
                                 let val (id, w') = W.schedule w {delay = d, payload = p}
                                 in (ids @ [id], w') end)
                              ([], freshWheel ()) indexed
                          val cancelId = List.nth (ids, cancelIdx)
                          val wCancelled = W.cancel w cancelId
                          val maxDelay = List.foldl (fn ((d, _), m) => Int.max (d, m)) 0 items
                          val (fired, _) = W.advance wCancelled (maxDelay + 1)
                          val naive =
                            insSort (fn ((d1, i1, _), (d2, i2, _)) =>
                                       d1 < d2 orelse (d1 = d2 andalso i1 < i2))
                                    (List.mapPartial
                                       (fn (i, (d, p)) => if i = cancelIdx then NONE else SOME (d, i, p))
                                       indexed)
                          val naivePayloads = List.map (fn (_, _, p) => p) naive
                        in
                          fired = naivePayloads
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* Cancelling an id that was never issued (well beyond any id this
         script could have produced) is a no-op: pending and future firing
         behaviour are unchanged. *)
      val () =
        Harness.check "prop: cancelling an unknown id is a no-op"
          (case Check.quickCheck
                  (Check.forAll (Check.tuple2 (genDelay, genPayload))
                     (fn (d, p) => "delay=" ^ Int.toString d ^ " payload=" ^ Int.toString p)
                     (fn (d, p) =>
                        let
                          val (id, w) = W.schedule (freshWheel ()) {delay = d, payload = p}
                          val w2 = W.cancel w (id + 1000000)
                          val pendingSame = W.pending w2 = W.pending w
                          val (fired1, _) = W.advance w d
                          val (fired2, _) = W.advance w2 d
                        in
                          pendingSame andalso fired1 = fired2
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)
    in
      ()
    end
end

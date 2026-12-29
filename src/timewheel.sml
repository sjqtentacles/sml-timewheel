(* timewheel.sml

   Implementation of `TIME_WHEEL` as a pure, opaque `TimeWheel` structure: a
   hierarchical timing wheel threaded through Basis-library values with no
   mutable state, FFI, clock, or randomness, so a given sequence of `schedule`
   / `advance` / `cancel` calls yields byte-identical results under MLton and
   Poly/ML.

   Representation
   --------------
   Every armed timer is reduced to a single fact: the absolute tick on which it
   must fire. We keep

     - `now`     : the current logical tick (starts at 0, moves only on advance);
     - `nextId`  : the id handed to the next `schedule` (strictly increasing);
     - `seq`     : a global insertion counter stamped onto every timer so that,
                   no matter how often a timer is re-bucketed by a cascade, its
                   original scheduling order can be recovered for deterministic
                   same-tick firing;
     - `count`   : how many timers are currently armed (so `pending` is O(1));
     - `levels`  : the hierarchy itself.

   Each level `i` has `size_i` slots and a granularity `g_i` ticks per slot,
   with `g_0 = 1` and `g_(i+1) = g_i * size_i`. A timer with absolute deadline
   `d` lives in the lowest level whose "digit" of `d` differs from the same
   digit of `now`; within that level it sits in slot `(d div g_i) mod size_i`.
   This is the classic kernel layout: the bottom wheel holds the near future at
   single-tick resolution, and coarser wheels hold the far future, cascading
   their contents down one slot at a time as the lower wheels complete a
   rotation. A timer is stored in a slot as a `timer` record; slots are plain
   lists kept in ascending `seq` order, which is exactly insertion order.

   Determinism
   -----------
   Firing walks one tick at a time. On each tick we cascade any higher levels
   that have just rolled over (re-inserting their due slot relative to the new
   `now`), then fire the bottom slot for the new tick. Re-insertion and firing
   both respect ascending `seq`, so the payload stream from one `advance` is a
   pure function of the schedule history. *)

structure TimeWheel :> TIME_WHEEL =
struct
  type timerid = int

  (* One armed timer. `seq` is the global insertion stamp used to keep
     same-tick firing in scheduling order across cascades. *)
  type 'a timer =
    { id : timerid, deadline : int, seq : int, payload : 'a }

  (* One wheel level: `size` slots, each `g` ticks wide, slots indexed 0..size-1
     and holding timers in ascending-`seq` order. *)
  type 'a level =
    { size : int, g : int, slots : 'a timer list vector }

  type 'a t =
    { now    : int
    , nextId : int
    , seq    : int
    , count  : int
    , levels : 'a level vector }

  (* The last tick the clock can reach: the largest `int` under MLton, and the
     same limit under Poly/ML so both compilers accept the same calls. It also
     bounds every level's granularity. *)
  val maxTick = 2147483647

  (* ---- small helpers ---- *)

  (* Update index `i` of a vector functionally. *)
  fun vupdate (v, i, x) = Vector.mapi (fn (j, y) => if j = i then x else y) v

  (* Insert a timer into a slot list, keeping it ascending by `seq`. Since
     `seq` only ever increases, a freshly scheduled timer appends at the end,
     but cascaded timers (older `seq`) slot back into their original order. *)
  fun insertBySeq (t : 'a timer, slot : 'a timer list) =
    case slot of
      [] => [t]
    | s :: rest =>
        if #seq t < #seq s then t :: s :: rest
        else s :: insertBySeq (t, rest)

  (* The level a timer with deadline `d` belongs to, given the current `now`:
     the lowest level `i` whose span `g_i * size_i` still covers the distance
     `d - now`, clamped to the top level for deadlines beyond the wheel's full
     range. This is the kernel's range test -- level 0 holds the next `size_0`
     ticks, level 1 the next `size_0 * size_1`, and so on. Returns the level
     index.

     The bound is a STRICT `<`, not `<=`: level i's slot index is
     `(deadline div g) mod size`, which can only distinguish `ticksAway`
     values in `[0, g*size - 1]` -- exactly `g*size` distinct residues. A
     `ticksAway` of precisely `g*size` aliases to the same slot as
     `ticksAway = 0`, so admitting it into level i lets a timer get cascaded
     into level 0 (or any lower level) at a slot that fires on the very same
     tick it was re-placed on -- a full level-span before its real deadline.
     (Found by property-based testing: schedule a timer whose distance from
     `now` at cascade time lands exactly on a level boundary, e.g. ticksAway
     = 8 for an 8-slot level 0 -- it fired 8 ticks early.) *)
  fun levelFor (levels : 'a level vector, now, d) =
    let
      val n = Vector.length levels
      val ticksAway = d - now
      fun go i =
        if i >= n - 1 then n - 1
        else
          let val { g, size, ... } = Vector.sub (levels, i)
          in
            if ticksAway < g * size then i else go (i + 1)
          end
    in
      go 0
    end

  (* Place a timer into the appropriate level/slot relative to `now`. *)
  fun place (levels : 'a level vector, now, t : 'a timer) =
    let
      val i = levelFor (levels, now, #deadline t)
      val lvl as { size, g, slots } = Vector.sub (levels, i)
      val idx = (#deadline t div g) mod size
      val slots' = vupdate (slots, idx, insertBySeq (t, Vector.sub (slots, idx)))
    in
      vupdate (levels, i, { size = size, g = g, slots = slots' })
    end

  (* ---- make ---- *)

  fun make {wheelSizes : int list} : 'a t =
    let
      val () = if List.null wheelSizes then raise Domain else ()
      val () = if List.exists (fn s => s < 2) wheelSizes then raise Domain else ()
      (* Build levels with cumulative granularities g_0 = 1, g_(i+1) = g_i*size_i. *)
      (* The top level's own span is never needed, so it is not computed. *)
      fun level (g, size) =
        { size = size, g = g, slots = Vector.tabulate (size, fn _ => []) }
      fun build (_, []) = []
        | build (g, [size]) = [level (g, size)]
        | build (g, size :: rest) =
            if g > maxTick div size then raise Domain
            else level (g, size) :: build (g * size, rest)
    in
      { now = 0
      , nextId = 0
      , seq = 0
      , count = 0
      , levels = Vector.fromList (build (1, wheelSizes)) }
    end

  (* ---- schedule ---- *)

  fun schedule (w : 'a t) {delay : int, payload : 'a} : timerid * 'a t =
    if delay < 1 orelse delay > maxTick - #now w then raise Domain
    else
      let
        val { now, nextId, seq, count, levels } = w
        val t = { id = nextId, deadline = now + delay, seq = seq, payload = payload }
        val levels' = place (levels, now, t)
      in
        ( nextId
        , { now = now
          , nextId = nextId + 1
          , seq = seq + 1
          , count = count + 1
          , levels = levels' } )
      end

  (* ---- advance ---- *)

  (* Empty a level's slot, returning (the timers it held, the level with that
     slot cleared). *)
  fun takeSlot (lvl : 'a level, idx) =
    let
      val { size, g, slots } = lvl
      val taken = Vector.sub (slots, idx)
      val slots' = vupdate (slots, idx, [])
    in
      (taken, { size = size, g = g, slots = slots' })
    end

  (* Cascade higher levels that have just rolled over at the new `now`. For
     each level i >= 1 in turn: if `now` is a multiple of g_i (the lower wheels
     just completed a rotation into this level), empty this level's current
     slot and re-place those timers relative to `now` -- which pushes them into
     lower levels (or fires them on this very tick via level 0). Stop at the
     first level that did not roll over. Returns the updated levels. *)
  fun cascade (levels : 'a level vector, now) =
    let
      val n = Vector.length levels
      fun go (levels, i) =
        if i >= n then levels
        else
          let val { g, ... } = Vector.sub (levels, i)
          in
            if now mod g <> 0 then levels   (* this level (and higher) unchanged *)
            else
              let
                val lvl = Vector.sub (levels, i)
                val { size, ... } = lvl
                val idx = (now div g) mod size
                val (due, lvl') = takeSlot (lvl, idx)
                val levels1 = vupdate (levels, i, lvl')
                val levels2 =
                  List.foldl (fn (t, ls) => place (ls, now, t)) levels1 due
              in
                go (levels2, i + 1)
              end
          end
    in
      go (levels, 1)
    end

  (* Advance exactly one tick: bump `now`, cascade rolled-over levels, then fire
     the timers in the bottom wheel's slot that are due on the new tick. Only
     when the bottom wheel is also the top one can the slot hold later timers
     (whole rotations away); those stay where they are. Returns the payloads
     fired (in slot/insertion order) and the new wheel. *)
  fun tick (w : 'a t) : 'a list * 'a t =
    let
      val { now, nextId, seq, count, levels } = w
      val now' = now + 1
      val cascaded = cascade (levels, now')
      val lvl0 = Vector.sub (cascaded, 0)
      val { size = size0, ... } = lvl0
      val idx0 = now' mod size0
      val (slot, { size, g, slots }) = takeSlot (lvl0, idx0)
      val (fired, later) = List.partition (fn t => #deadline t = now') slot
      val slots' = if List.null later then slots else vupdate (slots, idx0, later)
      val levels' = vupdate (cascaded, 0, { size = size, g = g, slots = slots' })
      val payloads = List.map #payload fired
    in
      ( payloads
      , { now = now'
        , nextId = nextId
        , seq = seq
        , count = count - List.length fired
        , levels = levels' } )
    end

  fun advance (w : 'a t) n : ('a list) * 'a t =
    if n < 0 orelse n > maxTick - #now w then raise Domain
    else
      let
        fun go (w, 0, acc) = (List.concat (List.rev acc), w)
          | go (w, k, acc) =
              let val (fired, w') = tick w
              in go (w', k - 1, fired :: acc) end
      in
        go (w, n, [])
      end

  (* ---- cancel ---- *)

  (* Drop the timer with id `tid` from a slot list, reporting whether it was
     found so the global count can be decremented. *)
  fun dropFromSlot (slot : 'a timer list, tid) =
    let
      fun go [] = ([], false)
        | go (t :: rest) =
            if #id t = tid then (rest, true)
            else let val (rest', hit) = go rest in (t :: rest', hit) end
    in
      go slot
    end

  fun cancel (w : 'a t) tid : 'a t =
    let
      val { now, nextId, seq, count, levels } = w
      (* Walk levels then slots; stop at the first (and only) match. *)
      val nLevels = Vector.length levels
      fun scanLevels i =
        if i >= nLevels then NONE
        else
          let
            val { size, g, slots } = Vector.sub (levels, i)
            fun scanSlots j =
              if j >= size then NONE
              else
                let val (slot', hit) = dropFromSlot (Vector.sub (slots, j), tid)
                in
                  if hit then SOME (i, g, size, vupdate (slots, j, slot'))
                  else scanSlots (j + 1)
                end
          in
            case scanSlots 0 of
              SOME found => SOME found
            | NONE => scanLevels (i + 1)
          end
    in
      case scanLevels 0 of
        NONE => w                          (* unknown / spent id: no-op *)
      | SOME (i, g, size, slots') =>
          { now = now
          , nextId = nextId
          , seq = seq
          , count = count - 1
          , levels = vupdate (levels, i, { size = size, g = g, slots = slots' }) }
    end

  (* ---- pending ---- *)

  fun pending (w : 'a t) = #count w
end

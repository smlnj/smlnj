(* cfa.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * An efficient implementation of the 0-CFA analysis.  For sparseness, the
 * result describes flow of functions.  The result is two lookup functions:
 * - lookup: lvar -> { known: CPS.function list, unknown: bool } option
 *   For each variable, `known` lists all functions that could flow to it and
 *   `unknown` is true when that list is incomplete (i.e., external functions
 *   and escaping internal functions can also flow to it). NONE means that this
 *   variable has no function values, either becuase this variable is
 *   unreachable or this variable can only be non-function values such as a
 *   tuple.
 * - flow: function -> { known: lvar list, escape: bool }
 *   It's the inverse of `lookup`, which lists which variables can be bound to
 *   this function (transitively) and whether this function escapes.
 * This pair of functions is used to derive a "web" and a control-flow graph.
 *
 * PERFORMANCE NOTE:
 * Neither functions cache the result --- each time the function is applied, the
 * result is summarized from the "analysis state."  If a downstream analysis
 * needs repeated look-up, it has to provide its own caching mechanism to be
 * efficient.  As it turns out, however, this pattern is rare as each analysis
 * typically looks up each variable once.  In addition, the functions close over
 * the entire analysis state, so it is imperative that the functions not be
 * inadvertently closed over by some long-living structure, and be unreachable
 * after the last use, so that the analysis state, which can be pretty big, can
 * be garbage-collected.
 *)
signature CFA = sig
  type functions = { known: CPS.function list, unknown: bool }
  type variables = { known: CPS.lvar list, escape: bool }
  type result = {
    lookup: LambdaVar.lvar -> functions option,
    flow  : CPS.function -> variables
  }
  val analyze : SyntacticInfo.t * CPS.function -> result
end

structure CFA :> CFA = struct

  structure Syn = SyntacticInfo

  exception Impossible of string

  (* C++ Boost's hash_combine *)
  fun hashMix x =
    let val m1 = 0wx21f0aaad
        val m2 = 0wx735a2d97
        val x  = Word.xorb (x, Word.>> (x, 0w16))
        val x  = x * m1
        val x  = Word.xorb (x, Word.>> (x, 0w15))
        val x  = x * m2
        val x  = Word.xorb (x, Word.>> (x, 0w15))
    in  x
    end

  fun hashCombine (hash1, hash2) =
    hashMix (hash1 + 0wx9e3779b9 + hash2)

  structure LV = struct
    open LambdaVar
    structure MonoSet = HashSetFn(Tbl.Key)
  end

  type lvar = LV.lvar
  type functions = { known: CPS.function list, unknown: bool }
  type variables = { known: CPS.lvar list, escape: bool }
  type result = {
    lookup: LambdaVar.lvar -> functions option,
    flow  : CPS.function -> variables
  }

  (* An abstract value of analysis -- the analysis "flows" these values to
   * variables, i.e., v --> x. *)
  structure Value :> sig
    datatype t
      = Function  of CPS.function
          (* A function, really a closure, but since this is a monovariant
           * analysis, the free variables can just be looked up by the names. *)
      | Record    of int * lvar
          (* Record (i, x) says that field i (of a record) obtains its values
           * from x. For example, `RECORD(x1, x2, x3) -> y` in CPS will result
           * in the flows: `Record (0, x1) --> y`, `Record (1, x2) --> y, and
           * `Record (2, x3) --> y`. Selecting that field creates a propagation
           * edge from x to the result. *)
      | RecordAny of int
          (* RecordAny i describes that a field is opaque. Selecting from i gets
           * an Any value. *)
      | Value     of CPS.cty
          (* The `Any` value -- an opaque value of the indicated CPS type. The
           * type is useful only to a limited extent here, because the IR has a
           * very loose interpretation of types. *)

    val hash : t -> word
    val same : t * t -> bool
    val toString : t -> string

    structure Set : ORD_SET where type Key.ord_key = t
    structure HashSet : MONO_HASH_SET where type Key.hash_key = t
  end = struct
    datatype t = Function  of CPS.function
               | Record    of int * lvar
               | RecordAny of int
               | Value     of CPS.cty

    fun hash v =
      let val funtag = 0w0
          val rectag = 0w1
          val valtag = 0w3
          val rcatag = 0w4
          val hashvar = Word.fromInt o LV.toId
          fun hashTy (CPS.NUMt _) = 0w0
            | hashTy (CPS.PTRt _) = 0w1
            | hashTy (CPS.FUNt)   = 0w2
            | hashTy (CPS.FLTt _) = 0w3
            | hashTy (CPS.CNTt _) = 0w4
            | hashTy (CPS.ENUMt)  = 0w5
      in  case v
            of Function f => hashCombine (funtag, hashvar (#2 f))
             | Record (i, v) => hashCombine (Word.fromInt i + 0w4, hashvar v)
             | RecordAny i => hashMix (Word.fromInt i + 0w8)
             | Value ty => hashCombine (valtag, hashTy ty)
      end

    fun same (Function f1, Function f2) = LV.same (#2 f1, #2 f2)
      | same (Record (i1, v1), Record (i2, v2)) =
          i1 = i2 andalso LV.same (v1, v2)
      | same (RecordAny i1, RecordAny i2) = i1 = i2
      | same (Value ty1, Value ty2) =
          (case (ty1, ty2) (* Do we only care about the first level? *)
             of (CPS.NUMt _, CPS.NUMt _) => true
              | (CPS.ENUMt, CPS.ENUMt) => true
              | (CPS.PTRt _, CPS.PTRt _) => true
              | (CPS.FUNt, CPS.FUNt) => true
              | (CPS.FLTt _, CPS.FLTt _) => true
              | (CPS.CNTt _, CPS.CNTt _) =>
                  (* CHECK: are all continuations equal? *) true
              | _ => false)
      | same _ = false

    fun compare (Function f1, Function f2) = LV.compare (#2 f1, #2 f2)
      | compare (Function _, _) = GREATER
      | compare (_, Function _) = LESS
      | compare (Record (i1, v1), Record (i2, v2)) =
          (case LV.compare (v1, v2)
             of EQUAL => Int.compare (i1, i2)
              | order => order)
      | compare (Record _, _) = GREATER
      | compare (_, Record _) = LESS
      | compare (RecordAny i1, RecordAny i2) = Int.compare (i1, i2)
      | compare (RecordAny _, _) = GREATER
      | compare (_, RecordAny _) = LESS
      | compare (Value ty1, Value ty2) =
          (case (ty1, ty2)
             of (CPS.NUMt _, CPS.NUMt _) => EQUAL
              | (CPS.NUMt _, _) => GREATER
              | (_, CPS.NUMt _) => LESS
              | (CPS.ENUMt, CPS.ENUMt) => EQUAL
              | (CPS.ENUMt, _) => GREATER
              | (_, CPS.ENUMt) => LESS
              | (CPS.PTRt _, CPS.PTRt _) => EQUAL
              | (CPS.PTRt _, _) => GREATER
              | (_, CPS.PTRt _) => LESS
              | (CPS.FUNt, CPS.FUNt) => EQUAL
              | (CPS.FUNt, _) => GREATER
              | (_, CPS.FUNt) => LESS
              | (CPS.FLTt _, CPS.FLTt _) => EQUAL
              | (CPS.FLTt _, _) => GREATER
              | (_, CPS.FLTt _) => LESS
              | (CPS.CNTt _, CPS.CNTt _) => (* CHECK *) EQUAL)

    fun toString (Function f) = LV.lvarName (#2 f) ^ "[f]"
      | toString (Record (i, v)) =
          concat ["{.", Int.toString i, " = ", LV.lvarName v, "} [R]"]
      | toString (RecordAny i) =
          concat ["{.", Int.toString i, " = Any } [R]"]
      | toString (Value cty) = CPSUtil.ctyToString cty

    structure Set = RedBlackSetFn(struct
      type ord_key = t
      val compare = compare
    end)

    structure HashSet = HashSetFn(struct
      type hash_key = t
      val hashVal = hash
      val sameKey = same
    end)
  end

  infix 6 >-> -->

  (* Facts record discovered flow and escape information. Processing a new
   * fact derives further facts until there is no more work. *)
  structure Fact :> sig
    datatype t
      = >-> of lvar * lvar
          (* x >-> y: all values reaching x also flow to y. *)
      | --> of Value.t * lvar
          (* v --> x: the abstract value v reaches x. *)
      | /-- of CPS.function
          (* /-- f: f escapes. *)
      | --/ of lvar
          (* --/ x: All values reaching this variable escape. *)

    val toString : t -> string
    val hash : t -> word
    val same : t * t -> bool
    val priority : t -> int

    structure Priority : PRIORITY       where type item = t
    structure HashSet : MONO_HASH_SET   where type Key.hash_key = t
    structure HashTbl : MONO_HASH_TABLE where type Key.hash_key = t
  end = struct
    datatype t = >-> of lvar * lvar
               | --> of Value.t * lvar
               | /-- of CPS.function
               | --/ of lvar

    fun toString (x >-> y) = concat [LV.lvarName x, " >-> ", LV.lvarName y]
      | toString (v --> y) = concat [Value.toString v, " --> ", LV.lvarName y]
      | toString (/-- f) = concat ["/-- ", LV.lvarName (#2 f)]
      | toString (--/ v) = concat [LV.lvarName v, " --/"]

    fun hash f =
      let val com = hashCombine and hv = Word.fromInt o LV.toId
      in  case f
            of (x >-> y) => com (hv x, hv y)
             | (v --> y) => com (com (Value.hash v, hv y), 0w1)
             | (/-- f) => com (hv (#2 f), 0w2)
             | (--/ v) => com (hv v, 0w3)
      end

    fun same (x1 >-> y1, x2 >-> y2) =
          LV.same (x1, x2) andalso LV.same (y1, y2)
      | same (v1 --> y1, v2 --> y2) =
          Value.same (v1, v2) andalso LV.same (y1, y2)
      | same (/-- f1, /-- f2) = LV.same (#2 f1, #2 f2)
      | same (--/ v1, --/ v2) = LV.same (v1, v2)
      | same _ = false

    fun priority (x >-> y) = 1
      | priority (v --> y) = 3
      | priority (/-- f) = 2
      | priority (--/ v) = 4

    structure Priority : PRIORITY = struct
      type priority = int
      val compare = Int.compare
      type item = t
      val priority = priority
    end

    structure Key : HASH_KEY = struct
      type hash_key = t
      val hashVal = hash
      val sameKey = same
    end
    structure HashSet = HashSetFn(Key)
    structure HashTbl = HashTableFn(Key)
  end

  datatype fact  = datatype Fact.t
  datatype value = datatype Value.t
  datatype cexp  = datatype CPS.cexp
  datatype either = datatype Either.either

  (* The Work Queue.  After some "studies" (i.e., many trials and errors), the
   * queue that works the best is have different queues for the different kinds
   * of facts.  The ordering within a queue doesn't seem to matter; thus, a list
   * is used and enqueuing is prepending.  The current priorities are to process
   * the facts in the following order:
   *   - --/ v: establishing escaping variables, i.e., sinks, early helps
   *     shortcutting propagation.
   *   - v --> y: registering a new value for a variable exposes more flows.
   *   - /-- f: processing an escaping function adds unknown values to all of
   *     its arguments, helping the --/ v facts.
   *   - x >-> y: the best case is propagation is where all values of `x` are
   *     saturated and are bulk-copied to `y`, so this is last.
   * All four queues must be empty before the analysis has converged.
   *
   * There are definitely more research opportunities here to make a rigorous
   * analysis of the priorities but this works well enough. *)
  structure Queue :> sig
    type t
    val mkQueue : unit -> t
    val enqueue : t * Fact.t -> unit
    val next    : t -> Fact.t option
    val length  : t -> int
  end = struct
    type t = {
      q1: Fact.t list ref,
      q2: Fact.t list ref,
      q3: Fact.t list ref,
      q4: Fact.t list ref
    }

    fun mkQueue () : t = {q1=ref [], q2=ref [], q3=ref [], q4=ref[]}

    fun getQueue ({q1, q2, q3, q4}, x >-> y) = q1
      | getQueue ({q1, q2, q3, q4}, v --> y) = q3
      | getQueue ({q1, q2, q3, q4}, /-- f) = q2
      | getQueue ({q1, q2, q3, q4}, --/ v) = q4

    fun enqueue (queue, fact) =
      let val queue = getQueue (queue, fact)
      in  queue := fact :: (!queue)
      end

    (* TODO: Try CPS-convert `next`
     * TODO: Try flatten the case *)
    fun next ({q1, q2, q3, q4}: t) =
      let fun next queue =
            (case !queue
               of [] => NONE
                | (fact :: queue') => (queue := queue'; SOME fact))
      in  case next q4
            of SOME v => SOME v
             | NONE =>
                 (case next q3
                    of SOME v => SOME v
                     | NONE =>
                         (case next q2
                            of SOME v => SOME v
                             | NONE => next q1))
      end

    fun next ({q1, q2, q3, q4}: t) =
      let fun next (queue, k) =
            (case !queue
               of [] => k ()
                | (fact :: queue') => (queue := queue'; SOME fact))
      in  next (q4, fn () =>
            next (q3, fn () =>
              next (q2, fn () =>
                next (q1, fn () => NONE))))
      end

    fun next ({q1, q2, q3, q4}: t) =
      (case (q4, q3, q2, q1)
         of (ref (fact :: q4'), _, _, _) => (q4 := q4'; SOME fact)
          | (_, ref (fact :: q3'), _, _) => (q3 := q3'; SOME fact)
          | (_, _, ref (fact :: q2'), _) => (q2 := q2'; SOME fact)
          | (_, _, _, ref (fact :: q1')) => (q1 := q1'; SOME fact)
          | _ => NONE)

    fun length ({q1, q2, q3, q4}: t) =
      let fun length (ref lst) = List.length lst
      in  length q1 + length q2 + length q3 + length q4
      end
  end

  (* Facts are entered before they are queued, so membership includes pending
   * work. This prevents repeated discoveries from growing the work list. *)
  structure FactSet :> sig
    type t
    (* TODO: need comments *)
    val mk : int -> t
    val add            : t -> Fact.t -> bool
    val member         : t -> Fact.t -> bool
    val merge          : t -> lvar * lvar -> (Value.t -> unit) -> unit
    val forallValuesOf : t -> lvar -> (Value.t -> unit) -> unit
    val transitivity   : t -> Value.t * lvar -> (Fact.t -> unit) -> unit
    val lookup : t -> lvar -> functions option
    val getFlow : t -> CPS.function -> variables
    val dump : t -> unit
  end = struct
    type t = {
      (* row(i) = { j | i >-> j ∈ R } *)
      row    : LV.MonoSet.set LV.Tbl.hash_table,
      (* store(i) = { v | v --> i ∈ R } *)
      store  : Value.HashSet.set LV.Tbl.hash_table,
      (* sink = { v | --/ v ∈ R } *)
      sink   : LV.MonoSet.set,
      (* escape = { f | /-- f ∈ R } *)
      escape : CPS.FunHashSet.set
    }

    structure LVS = LV.MonoSet
    structure LVT = LV.Tbl
    structure VS  = Value.HashSet

    exception FactSet
    fun mk hint = {
      row = LV.Tbl.mkTable (hint, FactSet),
      store = LV.Tbl.mkTable (hint, FactSet),
      sink  = LV.MonoSet.mkEmpty (hint div 5),
      escape = CPS.FunHashSet.mkEmpty (hint div 5)
    }

    fun add ({row, store, sink, escape}: t) =
      fn x >-> y =>
          (case LVT.find row x
             of SOME set =>
                  if LVS.member (set, y) then
                    false
                  else
                    (LVS.add (set, y); true)
              | NONE =>
                  (LVT.insert row (x, LVS.mkSingleton y); true))
       | v --> x =>
          (case LVT.find store x
             of SOME set =>
                  if VS.member (set, v) then false else (VS.add (set, v); true)
              | NONE =>
                  (LV.Tbl.insert store (x, VS.mkSingleton v); true))
       | /-- f =>
          if CPS.FunHashSet.member (escape, f) then
            false
          else
            (CPS.FunHashSet.add (escape, f); true)
       | --/ v =>
          if LVS.member (sink, v) then false else (LVS.add (sink, v); true)

    fun member ({row, store, sink, escape}: t) =
      fn x >-> y =>
           (case LVT.find row x
              of SOME set => LVS.member (set, y)
               | NONE     => false)
       | v --> x =>
           (case LVT.find store x
              of SOME set => VS.member (set, v)
               | NONE     => false)
       | /-- f =>
           CPS.FunHashSet.member (escape, f)
       | --/ v =>
           LVS.member (sink, v)

    fun forallValuesOf ({store, ...}: t) v f =
      (case LVT.find store v
         of SOME set => VS.app f set
          | NONE => ())

    fun merge ({store, ...}: t) (src, dst) f =
      let val facts1' = LVT.find store src
          val facts2' = LVT.find store dst
      in  case (facts1', facts2')
            of (NONE, _) => ()
             | (SOME facts1, NONE) =>
                 (* The value sets are mutable, so this must be a copy. *)
                 let val facts2 = VS.copy facts1
                     val () = LVT.insert store (dst, facts2)
                 in  VS.app f facts2
                 end
             | (SOME facts1, SOME facts2) =>
                 let fun insert (fact, ()) =
                       if VS.member (facts2, fact) then
                         ()
                       else
                         (f fact; VS.add (facts2, fact)) (* TODO: swap *)
                 in  VS.fold insert () facts1
                 end
      end

    fun transitivity (t as {row, ...}: t) (v, x) f =
      (case LVT.find row x
         of SOME set =>
              LVS.app (fn y => if add t (v --> y) then f (v --> y) else ()) set
          | NONE => ())

    fun lookup ({store, ...}: t) v =
      (case LVT.find store v
         of NONE => NONE
          | SOME set =>
              let fun collect (Function f, {known, unknown}) =
                        {known=f::known, unknown=unknown}
                    | collect (Record _, acc) = acc
                    | collect (RecordAny _, acc) = acc
                    | collect (Value (CPS.FUNt | CPS.CNTt _ | CPS.PTRt _),
                               {known, unknown}) =
                        {known=known, unknown=true}
                    | collect (Value _, acc) = acc
              in  case VS.fold collect {known=[], unknown=false} set
                    of {known=[], unknown=false} => NONE
                     | result => SOME result
              end)

    fun getFlow ({escape, row, ...}: t) f =
      let val name = #2 f
          val escape = CPS.FunHashSet.member (escape, f)
      in  case LVT.find row name
            of NONE => { known=[name], escape=escape }
             | SOME set => { known=name :: LVS.toList set, escape=escape }
      end

    fun histogram (xs: int list) =
      let fun insert (x, map) =
            (case IntRedBlackMap.find (map, x)
               of SOME n => IntRedBlackMap.insert (map, x, n + 1)
                | NONE   => IntRedBlackMap.insert (map, x, 1))
          fun show (n, count, ()) =
            app print [Int.toString n, " | ", Int.toString count, "\n"]
          val hist = foldl insert IntRedBlackMap.empty xs
      in  IntRedBlackMap.foldli show () hist
      end

    fun sum (xs: int list) : string = (Int.toString (List.foldl (op+) 0 xs))

    fun dump ({row, store, sink, escape}: t) =
      let val puts = print o concat
          fun prow (x, set) =
            puts [LV.lvarName x, " >-> {",
                  String.concatWithMap " " LV.lvarName (LVS.listItems set),
                  (* Int.toString (LVS.numItems set), *)
                  "}\n"]
          fun pstore (x, vs) =
            puts [LV.lvarName x, " <-- {",
                  String.concatWithMap " " Value.toString (VS.listItems vs),
                  (* Int.toString (VS.numItems vs), *)
                  "}\n"]
          fun valueSetTally set =
            let fun v (Function _, ls) = 0 :: ls
                  | v (Record _, ls) = 1 :: ls
                  | v (RecordAny _, ls) = 4 :: ls
                  | v (Value _, ls) = 3 :: ls
                fun v (fact as Record _, ls) = Word.toInt (Value.hash fact mod 0w16) :: ls
                  | v (_, ls) = ls
            in  VS.fold v [] set
            end
          (* fun rowSizes (x, set, data) = LVS.bucketSizes set @ data *)
          (* fun storeSizes (x, set, data) = VS.numItems set :: data *)
          (* fun storeSizes (x, set, data) = valueSetTally set @ data *)
          (* val () = histogram (LVT.foldi rowSizes [] row) *)
          (* val () = print "-----------------------------------------\n" *)
          (* val () = histogram (LVT.foldi storeSizes [] store) *)
          (* val () = print ("x >-> y: " ^ sum (LVT.foldi rowSizes [] row) ^ "\n") *)
          (* val () = print ("v --> y: " ^ sum (LVT.foldi storeSizes [] store) ^ "\n") *)
          (* val () = print ("/-- f: " ^ sum [CPS.FunHashSet.numItems escape] ^ "\n") *)
          (* val () = print ("--/ v: " ^ sum [LVS.numItems sink] ^ "\n") *)
      in
          LVT.appi prow row;
          LVT.appi pstore store;
          puts ["/-- {",
                String.concatWithMap " " (LV.lvarName o #2)
                (CPS.FunHashSet.listItems escape),
                "}\n"];
          puts ["--/ {",
                String.concatWithMap " " LV.lvarName (LVS.listItems sink),
                "}\n"];
          ()
      end

  end

  structure Profiler :> sig
    type timer

    val fvo : timer
    val fuo : timer
    val trans : timer
    val member : timer
    val remember : timer
    val propa : timer

    val profile : timer -> ('a -> 'b) -> ('a -> 'b)
    val report  : unit -> unit

    val queueHighWater : int -> unit
  end = struct
    type timer = Time.time ref

    fun profile timer f a =
      let
        val start = Time.now ()
        val result = f a
        val stop = Time.now ()
        val diff = Time.- (stop, start)
        val () = timer := Time.+ (!timer, diff)
      in
        result
      end

    val fvo = ref Time.zeroTime
    val fuo = ref Time.zeroTime
    val trans = ref Time.zeroTime
    val member = ref Time.zeroTime
    val remember = ref Time.zeroTime
    val propa = ref Time.zeroTime
    val queuehw = ref 0

    fun report () =
      let val puts = app print
          (* val () = puts ["fvo :", Time.toString (!fvo), "\n"] *)
          (* val () = puts ["fuo :", Time.toString (!fuo), "\n"] *)
          (* val () = puts ["trans :", Time.toString (!trans), "\n"] *)
          (* val () = puts ["member :", Time.toString (!member), "\n"] *)
          (* val () = puts ["remember :", Time.toString (!remember), "\n"] *)
          (* val () = puts ["propa :", Time.toString (!propa), "\n"] *)
          val () = puts ["high water ", Int.toString (!queuehw), "\n"]
      in  ()
      end

    fun queueHighWater curr = queuehw := Int.max (!queuehw, curr)
  end

  structure Context :> sig
    type ctx
    val mk : Syn.t -> ctx
    val remember : ctx * Fact.t -> unit
    val next : ctx -> Fact.t option
    val dump : ctx -> unit
    val forallValuesOf : ctx -> lvar -> (Value.t -> unit) -> unit
    val merge : ctx -> lvar * lvar -> unit
    val forallUsesOf   : ctx -> lvar -> (CPS.cexp -> unit) -> unit
    val transitivity   : ctx -> Value.t * lvar -> unit
    val member : ctx -> Fact.t -> bool
    val result : ctx -> result
    (* val summary : ctx -> unit *)
  end = struct
    type ctx = {
      todo  : Queue.t,
      facts : FactSet.t,
      syn   : Syn.t
    }

    fun mk syn = {
      todo=Queue.mkQueue (),
      facts=FactSet.mk (Syn.numVars syn),
      syn=syn
    }

    fun next ({todo, ...}: ctx) =
      (* (Profiler.queueHighWater (Queue.length todo); Queue.next todo) *)
      Queue.next todo

    fun enqueue (todo, fact) = Queue.enqueue (todo, fact)

    fun remember ({todo, facts, ...}: ctx, fact) =
      if FactSet.add facts fact then enqueue (todo, fact) else ()

    fun forallUsesOf ({syn, ...}: ctx) x f =
      let val set = Syn.usePoints syn x
      in  CPS.Set.app f set
      end

    fun merge ({facts, todo, ...}: ctx) (src, dst) =
      FactSet.merge facts (src, dst) (fn v => enqueue (todo, v --> dst))

    fun forallUsesOf' ctx x f =
      Profiler.profile Profiler.fuo (forallUsesOf ctx x) f

    fun forallValuesOf ({facts, ...}: ctx) = FactSet.forallValuesOf facts

    fun forallValuesOf' ctx x f =
      Profiler.profile Profiler.fvo (forallValuesOf ctx x) f

    fun transitivity ({facts, todo, ...}: ctx) (v, x) =
      FactSet.transitivity facts (v, x) (fn f => enqueue (todo, f))

    fun transitivity' ctx vx =
      Profiler.profile Profiler.trans (transitivity ctx) vx

    fun member ({facts, ...}: ctx) f = FactSet.member facts f

    fun member' ctx f = Profiler.profile Profiler.member (member ctx) f

    fun dump {todo, facts, syn=_} =
      (print "Context:\n";
       FactSet.dump facts;
       ())

    fun result ({facts, ...}: ctx) =
      { lookup=FactSet.lookup facts, flow=FactSet.getFlow facts }


    (* fun summary ({facts, ...}: ctx) = *)
    (*   (print "Escaping: {"; *)
    (*    Fact.HashSet.app (fn (/-- f) => print (LV.lvarName (#2 f) ^ ", ") *)
    (*                       | _ => ()) facts; *)
    (*    print "}\n") *)
  end

  fun label _ = raise Impossible "Label generated before closure conversion"
  fun offset _ = raise Impossible "Offset"
  val bogusTy = CPSUtil.BOGt

  fun flowValue (value, dest) =
    (case value
       of (CPS.VAR v) => SOME (v >-> dest)
        | (CPS.LABEL l) => label ()
        | _ => NONE)

  fun varOf (CPS.VAR v) = v
    | varOf _           = raise Impossible "expected var"

  fun isFunTy (CPS.FUNt | CPS.CNTt _) = true
    | isFunTy _ = false

  fun fromType (v, CPS.NUMt { tag=false, ... }) = NONE
        (* Can a tagged number be cast into a function? *)
    | fromType (v, CPS.NUMt { tag=true, ... })  = NONE
    | fromType (v, CPS.FLTt _) = NONE
    | fromType (v, ty) = SOME (Value ty --> v)

  (* Only content reads that can carry functions need an unknown value. *)
  fun fromRead (v, ty as (CPS.FUNt|CPS.CNTt _|CPS.PTRt _)) =
        SOME (Value ty --> v)
    | fromRead _ = NONE

  (* Return the indices of all fields containing v, in field order.
   * The caller supplies a record in which v occurs. *)
  fun fieldsOf (fields : (CPS.value * CPS.accesspath) list, v) : int list =
    let fun check (CPS.VAR w, CPS.OFFp 0) = LV.same (v, w)
          | check (CPS.VAR _, _) = offset ()
          | check (_, _) = false
        fun go (_, [], acc) = List.rev acc
          | go (i, field :: rest, acc) =
              go (i + 1, rest, if check field then i :: acc else acc)
    in  case go (0, fields, [])
          of [] => raise Impossible "bug: indexOf not found"
           | indices => indices
    end

  (* Seed function definitions, external parameters, and opaque results from
   * reads and other sources. These facts do not depend on values reaching an
   * operand first.
   *
   * Refs, arrays, and vectors are all considered escaping. Reads of
   * function-bearing contents (e.g., gethdlr()) produce unknown values. We
   * leave the allocated containers untracked to keep the analysis sparse. *)
  fun initialize (syn, cps) =
    let
      val ctx = Context.mk syn
      fun add fact = Context.remember (ctx, fact)
      fun add' (SOME fact) = add fact
        | add' NONE = ()
      fun walkB (f as (kind, name, args, tys, body)) =
            (add (Function f --> name); walk body)
      and walk (RECORD (_, values, dest, cexp)) = walk cexp
        | walk (SELECT (_, _, _, _, cexp)) = walk cexp
        | walk (OFFSET _) = offset ()
        | walk (APP _) = ()
        | walk (FIX (bindings, cexp)) = (app walkB bindings; walk cexp)
        | walk (SWITCH (_, _, branches)) = app walk branches
        | walk (BRANCH (_, _, _, te, fe)) = (walk te; walk fe)
        | walk (SETTER (CPS.P.SETVAR, [CPS.VAR v], _, cexp)) =
            (add (--/ v); walk cexp)
        | walk (SETTER (_, _, _, cexp)) = walk cexp
        | walk (LOOKER (CPS.P.GETVAR, _, dest, cty, cexp)) =
            (add' (fromType (dest, cty)); walk cexp)
        | walk (LOOKER (CPS.P.GETHDLR, _, dest, _, cexp)) =
            (add (Value CPS.FUNt --> dest); walk cexp)
        | walk (LOOKER ((CPS.P.DEREF|CPS.P.SUBSCRIPT), _, dest, ty, cexp)) =
            (add' (fromRead (dest, ty)); walk cexp)
        | walk (LOOKER (_, _, _, _, cexp)) = walk cexp
        | walk (ARITH (_, _, dest, ty, cexp)) = walk cexp
        | walk (PURE ((CPS.P.SUBSCRIPTV|CPS.P.RECSUBSCRIPT),
                      _, dest, ty, cexp)) =
            (add' (fromRead (dest, ty)); walk cexp)
        | walk (PURE (_, _, _, _, cexp)) = walk cexp
        | walk (RCC (_, _, _, _, results, cexp)) =
            (app (add' o fromType) results; walk cexp)
    in
      add (/-- cps); walkB cps; ctx
    end

  fun run ctx =
    let
      fun add fact = Context.remember (ctx, fact)
      fun add' (SOME fact) = add fact
        | add' NONE = ()
      val forallValuesOf = Context.forallValuesOf ctx
      val forallUsesOf = Context.forallUsesOf ctx
      val transitivity = Context.transitivity ctx
      val member = Context.member ctx
      val merge = Context.merge ctx

      (* A store may mention x as its container rather than its payload. *)
      fun sink (CPS.VAR v, x) =
            if LV.same (v, x) then add (--/ x) else ()
        | sink _ = ()

      fun propagate (/-- (function as (kind, name, args, tys, body))) =
            ((ListPair.appEq (add' o fromType) (args, tys))
             handle e as ListPair.UnequalLengths =>
              (app print ["args=", String.concatWithMap "," LV.lvarName args,
                          "tys=", String.concatWithMap "," CPSUtil.ctyToString
                                  tys, "\n"]; raise e))
        | propagate (x >-> y) = merge (x, y)
        | propagate (--/ x) = forallValuesOf x escape
        (* New values inherit any escape fact already recorded for x. *)
        | propagate (v --> x) =
            (if member (--/ x) then escape v else ();
             transitivity (v, x);
             propagateValue (v, x))
      and propagateValue (Function (func as (_, _, formals, _, _)), x) =
        (* TODO: Comments *)
            forallUsesOf x
              (fn APP (_, f, args) =>
                    if LV.same (x, varOf f)
                      andalso List.length args = List.length formals then
                      (* Filter out arity-mismatch *)
                      ListPair.appEq (add' o flowValue) (args, formals)
                    else ()
                | SETTER (CPS.P.SETHDLR, _, _, _) => add (/-- func)
                | cexp => record (cexp, x))
        | propagateValue (Value (CPS.FUNt|CPS.CNTt _), x) =
            forallUsesOf x
              (fn APP (_, f, args) =>
                    let fun markEscape (CPS.VAR v) = add (--/ v)
                          | markEscape _ = ()
                    in  if LV.same (x, varOf f) then
                          List.app markEscape args
                        else ()
                    end
                | cexp => record (cexp, x))
        | propagateValue (Record (i', v), x) =
            forallUsesOf x
              (fn SELECT (i, _, dest, _, _) =>
                    if i = i' then add (v >-> dest) else ()
                | cexp => record (cexp, x))
        | propagateValue (RecordAny i', x) =
            forallUsesOf x
              (fn SELECT (i, _, dest, ty, _) =>
                    if i = i' then add' (fromType (dest, ty)) else ()
                | RECORD (CPS.RK_VECTOR, _, _, _) => ()
                | RECORD (_, fields, dest, _) =>
                    app (fn i => add (RecordAny i --> dest))
                        (fieldsOf (fields, x))
                | _ => ())
        | propagateValue (Value ty, x) =
            forallUsesOf x
              (fn SELECT (_, value, dest, ty, _) =>
                    add' (fromType (dest, ty))
                | APP (_, f, args) =>
                    (* Uniform value cannot be used as a function... in a sane
                     * type system. What could happen here is a (Value PTRt) may
                     * be produced, e.g. by deref(x) -> x [PTRt], and flow to a
                     * variable with a function type _without a cast_. So we
                     * must handle this case as well. *)
                    if LV.same (x, varOf f) then
                      List.app (fn (CPS.VAR v) => add (--/ v) | _ => ()) args
                    else ()
                | LOOKER ((CPS.P.DEREF|CPS.P.SUBSCRIPT), _, _, _, _) => ()
                | LOOKER (_, _, dest, ty, _) =>
                    add' (fromType (dest, ty))

                | RECORD (CPS.RK_VECTOR, _, _, _) => ()
                | RECORD (_, fields, dest, _) =>
                    app (fn i => add (RecordAny i --> dest))
                      (fieldsOf (fields, x))
                | PURE ((CPS.P.MAKEREF|CPS.P.MKSPECIAL|CPS.P.NEWARRAY0|
                         CPS.P.SUBSCRIPTV|CPS.P.RECSUBSCRIPT), _, _, _, _) =>
                    ()
                | PURE (_, _, dest, ty, _) =>
                    add' (fromType (dest, ty))

                | _ => ())
      and escape (Function f) = add (/-- f)
        | escape (Record (_, v)) =
              if not (member (--/ v)) then
                (add (--/ v); forallValuesOf v escape)
              else ()
        | escape (RecordAny _) = ()
        | escape (Value _) = ()
      and record (cexp, x) =
            (case cexp
               of RECORD (CPS.RK_VECTOR, fields, _, _) =>
                    app (fn (v, _) => sink (v, x)) fields
                | RECORD (_, fields, dest, _) =>
                    app (fn i => add (Record (i, x) --> dest))
                        (fieldsOf (fields, x))
                | PURE (CPS.P.MAKEREF, [v], _, _, _) => sink (v, x)
                | PURE (CPS.P.MKSPECIAL, [_, v], _, _, _) => sink (v, x)
                | SETTER ((CPS.P.ASSIGN|CPS.P.UNBOXEDASSIGN), [_, v], _, _) =>
                    sink (v, x)
                | SETTER ((CPS.P.UPDATE|CPS.P.UNBOXEDUPDATE),
                          [_, _, v], _, _) =>
                    sink (v, x)
                | LOOKER ((CPS.P.DEREF|CPS.P.SUBSCRIPT), v::_, _, _, _) =>
                    sink (v, x)
                | PURE ((CPS.P.SUBSCRIPTV|CPS.P.RECSUBSCRIPT|CPS.P.GETSEQDATA),
                        v::_, _, _, _) => sink (v, x)
                | PURE (CPS.P.CAST, _, dest, _, _) => add (x >-> dest)
                | _ => ())
      fun dump n = (print ("\r" ^ Int.toString n))
      fun dump _ = ()
      fun loop n =
        (case Context.next ctx
           of NONE => ()
            | SOME fact => (dump n; propagate fact; loop (n + 1)))
    in
      loop 0
    end

  fun timeit str thunk =
    let
      val start = Time.now ()
      val result = thunk ()
      val stop = Time.now ()
      val diff = Time.- (stop, start)
      val () = (print (str ^ Time.toString diff); print "\n")
    in
      result
    end

  fun analyze (syn, cps) =
    let val ctx = initialize (syn, cps)
        val () = run ctx
    in  Context.result ctx
    end
end

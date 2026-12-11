(* free-analysis.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Analyze the demand of free variable slots.
 * Each function in a module is given a "stage number." The basic algorithm is
 * as follows:
 *   - The top-level function is given the stage number 0.
 *   - Each user function is given 1 + the stage number of its enclosing
 *     function/continuation.
 *   - Each continuation is given 1 + the maximum stage number of its use
 *     sites.
 * The intuition for the continuation rules is better built when thinking of
 * the code not in CPS. In direct style, we can chop the body into _stages_
 * delineated by function calls. Each stage represents the block of code
 * between two function calls, and each function call increments the stage
 * number by 1. The end result of the continuation rule captures exactly that.
 *
 * The stage numbers are used as a simplistic view of variable lifetimes. Two
 * variables sharing the same stage number are assumed to be live at the same
 * time, and efforts will be made by the decision phase to allocate these
 * variables in a shared closure. If this module messes the calculation up,
 * the decision phase will make ineffective sharing decisions. (NOTE, it
 * wouldn't actually make _unsafe_-for-space decisions because ultimately it
 * decides if an environment record can be reused by looking whether its
 * content is a subset of its free variable. A bogus stage number assignment
 * will make such a record _unlikely_ to appear.)
 *
 * The control-flow information is used to prioritize one branch over another.
 * The stage numbers of variables used an unlikely or non-looping branch are
 * dropped, making the closures allocated in those branches expensive and
 * others cheap.
 *)

local

fun impossible message =
  ClosureUtil.impossible ("free-analysis", message)

(* shorthands *)
structure CF   = ControlFlow
structure LV   = LambdaVar
structure S    = SyntacticInfo
structure W    = Web
structure WC   = WebConvention
structure IS   = IntRedBlackSet
structure LM   = LV.Map
structure LS   = LV.Set

in (* local *)

structure FreeAnalysis :> sig

  type sn = int
    (* stage number *)

  type ltmap = IS.set LM.map
    (* map each variable to the stages (a set) where it is needed. *)

  type fvinfo = {
    fv : ltmap,
      (* a map of free variables to their uses *)
    lv : LV.Set.set option,
      (* set of free variables on the loop path *)
    sz : int * int,
      (* estimated frame-size of the current fun (gp and fp) *)
    fs : CPS.function list,
      (* immediate inner functions defined in the hot path *)
    fr : bool
      (* is called more frequently than it is bound *)
  }

  val classify : CPS.function -> CPS.function
    (* Assign each function a correct `funkind` and eliminate functions that are
     * never used.
     *
     * Specifically, known user functions with a continuation parameter becomes
     * KNOWN_REC. If the function is not recursive (i.e. there is no reference
     * to itself from its body), it can be refined to KNOWN. Functions without a
     * continuation parameter becomes KNOWN_TAIL.
     *)

  type finfo = {
    fvinfo: fvinfo,
    sn: sn,
    ekfun: bool
      (* This is a legacy metric, standing for (e)scaping-(k)nown (fun)ction.
       * This is true when the function is known function and it is captured by
       * an escaping function. Such a function should not be spread too
       * aggressively. *)
  }

  val analyze : S.t * CF.graph list -> (CPS.function -> finfo)
    (* calculate the finfo. *)

end = struct

  type sn = int
  type ltmap = IS.set LM.map
  type fvinfo = {
    fv : ltmap,
    lv : LV.Set.set option,
    sz : int * int,
    fs : CPS.function list,
    fr : bool
  }
  type finfo = { fvinfo: fvinfo, sn: sn, ekfun: bool }
  type fvtbl = fvinfo CPS.FunTbl.hash_table
  type sntbl = sn CPS.FunTbl.hash_table

  fun classify (cps: CPS.function): CPS.function =
    let fun merge ((esc1, rec1, fv1), (esc2, rec2, fv2)) =
          (LS.union (esc1, esc2), LS.union (rec1, rec2), LS.union (fv1, fv2))
        fun unbind (names, (escaping, recursive, free)) =
          (escaping, recursive, LS.subtractList (free, names))
        fun reachable (bindings, live) =
          let val next = foldl (fn (((_, name, _, _, _), (_, _, free)), acc) =>
                if LS.member (live, name) then LS.union (acc, free) else acc
              ) live bindings
          in  if LS.equal (live, next)
                then live
                else reachable (bindings, next)
          end
        fun uses (active, escaping, values) =
          let val names = LS.fromList (List.mapPartial
                (fn CPS.VAR v => SOME v | _ => NONE) values)
          in  (if escaping then names else LS.empty,
               LS.intersection (active, names), names)
          end
        fun funkind (escaping, (CPS.CONT, name, _, _, _)) =
              if LS.member (escaping, name)
                then CPS.CONT
                else CPS.KNOWN_CONT
          | funkind (escaping, (_, name, _, CPS.CNTt _ :: _, _)) =
              if LS.member (escaping, name)
                then CPS.ESCAPE
                else CPS.KNOWN_REC
          | funkind (escaping, (_, name, _, _, _)) =
              if LS.member (escaping, name) then
                raise impossible
                  "escaping-fun has zero cont, free-analysis.sml"
              else
                CPS.KNOWN_TAIL
        fun function (active, (fk, name, args, tys, body)) =
          let val (body, info) = walk (LS.add (active, name), body)
          in  ((fk, name, args, tys, body), unbind (args, info))
          end
        and walk (active, CPS.FIX (bindings, body)) =
              let val (body, info as (_, _, free)) = walk (active, body)
                  val bindings = map (fn f => function (active, f)) bindings
                  val live = reachable (bindings, free)
                  val bindings = List.filter
                    (fn ((_, name, _, _, _), _) => LS.member (live, name))
                    bindings
                  val info as (escaping, recursive, _) =
                    foldl (fn ((_, info), acc) =>
                      merge (info, acc)
                    ) info bindings
                  val bindings = map (
                    fn (f as (_, name, args, tys, body), _) =>
                      (funkind (escaping, f), name, args, tys, body)
                  ) bindings
                  val (known, other) =
                    List.partition (fn (fk, _, _, _, _) =>
                      fk = CPS.KNOWN_REC
                    ) bindings
                  val known =
                    case known
                      of [(_, name, args, tys, body)] =>
                           if LS.member (recursive, name)
                             then known
                             else [(CPS.KNOWN, name, args, tys, body)]
                       | _ => known
              in  (case known @ other
                    of [] => body
                     | bindings => CPS.FIX (bindings, body),
                   unbind (map #2 bindings, info))
              end
          | walk (active, e as CPS.APP (_, f, args)) =
              (e, merge (uses (active, false, [f]), uses (active, true, args)))
          | walk (active, CPS.RECORD (rk, fields, v, e)) =
              let val (e, info) = walk (active, e)
                  val info = unbind ([v], info)
              in  (CPS.RECORD (rk, fields, v, e),
                   merge (uses (active, true, map #1 fields), info))
              end
          | walk (active, CPS.SELECT (i, v, w, ty, e)) =
              let val (e, info) = walk (active, e)
                  val info = unbind ([w], info)
              in  (CPS.SELECT (i, v, w, ty, e),
                   merge (uses (active, false, [v]), info))
              end
          | walk (active, CPS.OFFSET (i, v, w, e)) =
              let val (e, info) = walk (active, e)
                  val info = unbind ([w], info)
              in  (CPS.OFFSET (i, v, w, e),
                   merge (uses (active, false, [v]), info))
              end
          | walk (active, CPS.SWITCH (v, label, es)) =
              let val results = map (fn e => walk (active, e)) es
                  val info = foldl (fn ((_, info), acc) =>
                    merge (info, acc)
                  ) (uses (active, false, [v])) results
              in  (CPS.SWITCH (v, label, map #1 results), info)
              end
          | walk (active, CPS.BRANCH (p, args, label, e1, e2)) =
              let val (e1, info1) = walk (active, e1)
                  val (e2, info2) = walk (active, e2)
              in  (CPS.BRANCH (p, args, label, e1, e2),
                   merge (uses (active, true, args), merge (info1, info2)))
              end
          | walk (active, CPS.SETTER (p, args, label, e)) =
              let val (e, info) = walk (active, e)
              in  (CPS.SETTER (p, args, label, e),
                   merge (uses (active, true, args), info))
              end
          | walk (active, CPS.LOOKER (p, args, v, ty, e)) =
              let val (e, info) = walk (active, e)
                  val info = unbind ([v], info)
              in  (CPS.LOOKER (p, args, v, ty, e),
                   merge (uses (active, true, args), info))
              end
          | walk (active, CPS.ARITH (p, args, v, ty, e)) =
              let val (e, info) = walk (active, e)
                  val info = unbind ([v], info)
              in  (CPS.ARITH (p, args, v, ty, e),
                   merge (uses (active, true, args), info))
              end
          | walk (active, CPS.PURE (p, args, v, ty, e)) =
              let val (e, info) = walk (active, e)
                  val info = unbind ([v], info)
              in  (CPS.PURE (p, args, v, ty, e),
                   merge (uses (active, true, args), info))
              end
          | walk (active, CPS.RCC (k, linkage, proto, args, results, e)) =
              let val (e, info) = walk (active, e)
                  val info = unbind (map #1 results, info)
              in  (CPS.RCC (k, linkage, proto, args, results, e),
                   merge (uses (active, true, args), info))
              end
    in  #1 (function (LS.empty, cps))
    end

  (* add a single lvar used at stage n *)
  fun addV (sn: sn) (v: CPS.lvar, l: ltmap): ltmap =
    LM.insertWith IS.union (l, v, IS.singleton sn)

  (* remove a single lvar *)
  fun rmvV (v: CPS.lvar, l: ltmap) =
    case LM.findAndRemove (l, v)
      of SOME (l, _) => l
       | NONE => l

  (* remove a set of lvars *)
  fun rmvSetV (vl: LV.Set.set, l: ltmap): ltmap =
    LV.Set.foldl rmvV l vl

  (* remove a set of lvars *)
  fun rmvListV (vl: CPS.lvar list, l: ltmap): ltmap =
    foldl rmvV l vl

  (* add a set of lvars used at stage n *)
  fun addSetV (vl: LV.Set.set, sn: sn, l: ltmap): ltmap =
    LV.Set.foldl (addV sn) l vl

  (* merge two sets of free vars with uses in both branches counted *)
  fun mergeUnion (l1: ltmap, l2: ltmap): ltmap =
    LM.unionWith IS.union (l1, l2)

  (* merge two sets of free vars with uses counted only when both branches use
   * them, otherwise the uses are counted as occurring at sn. *)
  fun mergeIntersect (sn: sn, l1: ltmap, l2: ltmap): ltmap =
    let fun merge (NONE, NONE) =
              raise impossible "merge: key absent from both input maps"
          | merge (SOME _, NONE) = SOME (IS.singleton sn)
          | merge (NONE, SOME _) = SOME (IS.singleton sn)
          | merge (SOME use1, SOME use2) =
              if IS.maxItem use1 = IS.maxItem use2 then
                SOME (IS.union (use1, use2))
              else
                SOME (IS.singleton sn)
    in  LM.mergeWith merge (l1, l2)
    end

  (* merge two sets of free vars with l1 dominating over l2. For a variable in
   * the `useless` set, if the variable is also used in `useful` set, it
   * inherits the uses from the `useful` map; if the variable is not in the
   * `useful` set, it is retained with a use at the current stage sn. This
   * preserves the variable while discarding the unlikely path's longer
   * lifetime estimate. *)
  fun mergeOverride (sn: sn, useful: ltmap, useless: ltmap): ltmap =
    let fun merge (NONE, NONE) =
              raise impossible "merge: key absent from both input maps"
          | merge (SOME useful, _) = SOME useful
          | merge (NONE, SOME _) = SOME (IS.singleton sn)
    in  LM.mergeWith merge (useful, useless)
    end

  fun mergeUnions (ls: ltmap list, l: ltmap): ltmap = foldl mergeUnion l ls

  fun findSN (f: CPS.lvar, default: sn, l: ltmap): sn =
    case LV.Map.find (l, f)
      of SOME uses => IS.maxItem uses
       | NONE => default

  fun addEntry (
    f: CPS.function,
    ltmap: ltmap,
    wl: LV.Set.set option,
    gsz: int,
    fsz: int,
    fs: CPS.function list,
    isFreq: bool,
    fvtbl: fvtbl
  ) =
    CPS.FunTbl.insert fvtbl (f, {
      fv=ltmap, lv=wl, sz=(gsz, fsz), fs=fs, fr=isFreq
    })

  fun mergeWL (NONE, NONE) = NONE
    | mergeWL (NONE, SOME vl) = SOME vl
    | mergeWL (SOME vl, NONE) = SOME vl
    | mergeWL (SOME vl1, SOME vl2) = SOME (LV.Set.union (vl1, vl2))

  fun rmvWL (_, NONE) = NONE
    | rmvWL (v: CPS.lvar, SOME set) = SOME (LV.Set.subtract (set, v))

  fun rmvListWL (vl: CPS.lvar list, wl: LV.Set.set option) =
    foldl rmvWL wl vl

  fun isKnown (CPS.CONT | CPS.ESCAPE) = false
    | isKnown _ = true

  fun isCont (CPS.CONT | CPS.KNOWN_CONT) = true
    | isCont _ = false

  fun isEscapingCont CPS.CONT = true
    | isEscapingCont _ = false

  fun shouldCountFrameSz (CPS.CONT | CPS.KNOWN_TAIL) = true
    | shouldCountFrameSz _ = false

  fun partBranch ([(s1, p1), (s2, p2)]: (CF.stage * CF.prob) list)
    : { likely: CF.stage list, unlikely: CF.stage list } =
        let val ((s1, p1), (s2, p2)) =
              if p1 >= p2 then
                ((s1, p1), (s2, p2))
              else
                ((s2, p2), (s1, p1))
        in  if p1 >= 0.5 andalso p1 >= 2.0 * p2 then
              { likely=[s1], unlikely=[s2] }
            else
              { likely=[s1, s2], unlikely=[] }
        end
    | partBranch stages =
        let fun isRecursive (CF.Stage { recursive, ... }) = recursive
            val (recs, nonrecs) = List.partition isRecursive (map #1 stages)
        in  case recs
              of [] => { likely=nonrecs, unlikely=[] }
               | _  => { likely=recs, unlikely=nonrecs }
        end

  fun mergeInfoUnion ((free1, wl1, gsz1, fsz1, fs1), (free2, wl2, gsz2, fsz2, fs2)) =
    (mergeUnion (free1, free2), mergeWL (wl1, wl2),
     Int.max (gsz1, gsz2), Int.max (fsz1, fsz2), fs1 @ fs2)

  fun mergeInfoIntersect (sn, (free1, wl1, gsz1, fsz1, fs1), (free2, wl2, gsz2, fsz2, fs2)) =
    (mergeIntersect (sn, free1, free2), mergeWL (wl1, wl2),
     Int.max (gsz1, gsz2), Int.max (fsz1, fsz2), fs1 @ fs2)

  fun freefix
    (ctx as (fvtbl: fvtbl, sntbl: sntbl,
             fmap: CF.function CPS.FunMap.map, kmap: CF.cont CPS.FunMap.map,
             mark: ltmap -> unit))
    (sn: sn)
    (free: ltmap)
    (isRecursive: bool)
    (f: CF.function)
    : ltmap * LV.Set.set option * int * int
  =
    let val CF.Function {
          cps=fcps as (fk, name, args, _, _), isClusterEntry, entry,
          callers=ref callerStages, ...
        } = f
        val addsn = CPS.FunTbl.insert sntbl
        val sn' = if isKnown fk then sn else sn + 1
        val (free, wl, gsz, fsz, fs) = (addsn (fcps, sn'); freevars ctx sn' entry)
        val free = rmvListV (args, free)
        val wl   = rmvListWL (args, wl)

        val callers =
          List.mapPartial (fn CF.Stage { function=ref f, ... } => f) callerStages
        val maxCallerSN =
          foldl (fn (CF.Function {cps, ...}, sn) =>
            case CPS.FunTbl.find sntbl cps
              of NONE => sn
               | SOME sn' => Int.max (sn, sn')
          ) (sn' + 1) callers
        val offset = maxCallerSN - sn'

        val nfree =
          if findSN (name, sn, free) <= sn then
            free
          else
            (mark free;
             LV.Map.map (IS.map (fn i => i + 1)) free) (* CONSIDER: + offset *)
        (* The above is a legacy hack -- literally, the code is labelled GROSS
         * HACK - NEEDS MORE WORK in freeclose.sml -- which is inherited here
         * since I haven't found a better implemenation.
         *
         * The following tests if the function's max use stage is greater than
         * `sn`, the current SN. Since the function's body is analyzed under
         * `sn`, this could only happen if the function is captured by an
         * escaping function (or a continuation); direct uses in the body do not
         * trigger this. For example,
         *
         *   fun f(x) =
         *     fun g(y) = ... f(y) ...   <-- this use of f will be sn + 1
         *     ... f(z) ...              <-- this use of f will be sn
         *
         * When this happens, we mark `f` as `ekfun`, which means that `f` is
         * captured in an escaping function, which restricts its spreading. We
         * also shift all of the use stages of `f`'s free variables by 1. This
         * encourages the closure decision to allocate a separate record for
         * `f`'s free variables to reduce `g`s closure obligation. By default,
         * if `f` is a known function, it spreads all variables used immediately
         * (`z` in the above example), which increases the closure size for `g`.
         * When we add 1 to it, `z` (and other free variables of `f`) will be
         * spilled into a record.
         *)

        val frequently =
          List.all (fn CF.Stage {recursive, ...} => recursive) callerStages
          andalso not isRecursive
        (* The "frequently called" metric is quite simplistic. It is only true
         * when the callers are on a recursive path and the function itself is
         * defined in a recursive path. If we resurrect the loop-nesting
         * analysis, we could actually compare which one is nested deeper.
         * Unfortunately, the control-flow graph is not regular enough to make
         * loop-nesting analysis useful.
         *)

        val () = addEntry (fcps, free, wl, gsz, fsz, fs, frequently, fvtbl)
        val (gsz, fsz) =
          if shouldCountFrameSz fk then
            let val CF.Stage { maxLiveGP, maxLiveFP, ... } = entry
            in  (maxLiveGP, maxLiveFP)
            end
          else
            (0, 0)
    in  (nfree, wl, gsz, fsz)
    end

  and freecnt
    (ctx as (fvtbl: fvtbl, sntbl: sntbl,
             fmap: CF.function CPS.FunMap.map, kmap: CF.cont CPS.FunMap.map,
             mark: ltmap -> unit))
    (sn: sn)
    (free: ltmap)
    (k: CF.cont)
    : ltmap * LV.Set.set option * int * int
  =
    let val CF.Cont { cps=fcps as (fk, name, args, _, _), stage } = k
        val addsn = CPS.FunTbl.insert sntbl
        val sn = findSN (name, sn, free)
        val sn' = if isKnown fk then sn else sn + 1
        val (free, wl, gsz, fsz, fs) = (addsn (fcps, sn'); freevars ctx sn' stage)
        val free = rmvListV (args, free)
        val wl   = rmvListWL (args, wl)

        val (gsz, fsz) =
          if shouldCountFrameSz fk then
            let val CF.Stage { maxLiveGP, maxLiveFP, ... } = stage
            in  (maxLiveGP, maxLiveFP)
            end
          else
            (0, 0)
        (* This is technically a bug, but this leads to better performance, so
         * I'm going to leave it here pending investigation.
         *
         * The bug is that gsz and fsz are rebound before they are stored in the
         * table. To the best of my recollection, the exact values of gsz and
         * fsz are never used; the only test is whether they are 0. *)

        val () = addEntry (fcps, free, wl, gsz, fsz, fs, false, fvtbl)
    in  (free, wl, gsz, fsz)
    end

  and freevars
    (ctx as (fvtbl: fvtbl, sntbl: sntbl,
             fmap: CF.function CPS.FunMap.map, kmap: CF.cont CPS.FunMap.map,
             mark: ltmap -> unit))
    (sn: sn)
    (stage: CF.stage)
    : ltmap * LV.Set.set option * int * int * CPS.function list
  =
    let val CF.Stage { succs, fixes, useGP, useFP, defGP, defFP,
                       recursive, ... } = stage
        val useSet = LV.Set.union (useGP, useFP)
        val defSet = LV.Set.union (defGP, defFP)
        (* CONSIDER: give branches a different SN to differentiate uses *)
        fun aggregateU (stages: CF.stage list) = foldl (fn (s, acc) =>
            mergeInfoUnion (freevars ctx sn s, acc)
          ) (LV.Map.empty, NONE, 0, 0, []) stages
        fun aggregateI (stages: CF.stage list) = foldl (fn (s, acc) =>
            mergeInfoIntersect (sn, freevars ctx sn s, acc)
          ) (LV.Map.empty, NONE, 0, 0, []) stages
        val addsn = CPS.FunTbl.insert sntbl
        val (free, wl, gsz, fsz, fs) =
          case succs
            of (CF.Return | CF.TailCall _) =>
                 (LV.Map.empty, NONE, 0, 0, [])
             | CF.Call (_, cont as CF.Cont { cps, ... }) =>
                 (LV.Map.empty, NONE, 0, 0, [])
             | (CF.Raise (cont as CF.Cont { cps, ... }) |
                CF.Join (cont as CF.Cont { cps, ... })) =>
                 (LV.Map.empty, NONE, 0, 0, [])
             | CF.Branch stages =>
                 let val { likely, unlikely } = partBranch stages
                     val (free1, wl1, gsz1, fsz1, fs1) = aggregateU likely
                     val (free2, _, _, _, _) = aggregateI unlikely
                 in  (mergeOverride (sn, free1, free2), wl1, gsz1, fsz1, fs1)
                 end
        val free = addSetV (useSet, sn, free)
        val wl = if recursive then mergeWL (wl, SOME useSet) else wl

        fun group (bindings, (free, nwl, gsz, fsz)) =
          let fun analyze (f as (fk, _, _, _, _)) =
                if isCont fk then
                  freecnt ctx sn free (CPS.FunMap.lookup (kmap, f))
                else
                  freefix ctx sn free recursive (CPS.FunMap.lookup (fmap, f))
              fun merge ((free', wl', gsz', fsz'), (free, nwl, gsz, fsz)) =
                (mergeUnion (free, free'), mergeWL (nwl, wl'),
                 Int.max (gsz, gsz'), Int.max (fsz, fsz'))
              (* Siblings share the incoming lifetime map; combine their
               * results after analyzing each one. *)
              val (free, nwl, gsz, fsz) =
                foldl merge (free, nwl, gsz, fsz) (map analyze bindings)
          in  (rmvListV (map #2 bindings, free), nwl, gsz, fsz)
          end

        val (free, nwl, gsz, fsz) = foldr group (free, NONE, gsz, fsz) fixes
        val fixes = List.concat fixes
        val free = rmvSetV (defSet, free)

        val wl =
          case wl
            of NONE => NONE
             | SOME wl =>
                 case nwl
                   of NONE => SOME (LV.Set.difference (wl, defSet))
                    | SOME nwl =>
                        SOME (LV.Set.difference (LV.Set.union (wl, nwl), defSet))
    in  (free, wl, gsz, fsz, fixes @ fs)
    end

  fun analyze (syn: S.t, graphs: CF.graph list) =
    let fun union x = CPS.FunMap.unionWith #1 x
        val (fmap, kmap) =
          foldl (fn (CF.Graph { fmap, kmap, ... }, (fm, km)) =>
            (union (fmap, fm), union (kmap, km))
          ) (CPS.FunMap.empty, CPS.FunMap.empty) graphs
        val fvtbl =
          CPS.FunTbl.mkTable (S.numFuns syn,
            impossible "analyze: missing free-variable entry")
        val sntbl =
          CPS.FunTbl.mkTable (S.numFuns syn,
            impossible "analyze: missing stage number")
        val known = S.foldF syn (fn ((fk, name, _, _, _), known) =>
          if isKnown fk then LS.add (known, name) else known) LS.empty
        val ekfuns = ref LS.empty
        fun mark free = LM.appi (fn (v, _) =>
          if LS.member (known, v)
            then ekfuns := LS.add (!ekfuns, v)
            else ()
        ) free
        val top = CPS.FunMap.lookup (fmap, S.topLevel syn)
                  handle NotFound => raise NotFound
        val _ =
          freefix (fvtbl, sntbl, fmap, kmap, mark) 0 LV.Map.empty false top
    in  fn f => {
          fvinfo=CPS.FunTbl.lookup fvtbl f,
          sn=CPS.FunTbl.lookup sntbl f,
          ekfun=LS.member (!ekfuns, #2 f)
        }
    end

end (* structure FreeAnalysis *)

end (* local *)

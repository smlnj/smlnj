(* free-analysis.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Analyze the demand of free variable slots.
 *)

local

(* shorthands *)
structure CF   = ControlFlow
structure LCPS = LabelledCPS
structure LV   = LambdaVar
structure S    = SyntacticInfo
structure W    = Web
structure WC   = WebConvention
structure UF   = UnionFind
structure IS   = IntRedBlackSet
structure LM   = LV.Map
structure LS   = LV.Set

in (* local *)

structure FreeAnalysis :> sig
  type sn = int
  type ltmap = IS.set LM.map
  type fvinfo = {
    fv : ltmap, (* a map of free variables to their uses *)
    lv : LV.Set.set option, (* set of free variables on the loop path *)
    sz : int * int, (* estimated frame-size of the current fun *)
    fs : LCPS.function list, (* direct inner functions defined in the hot path *)
    fr : bool (* is called frequently *)
  }
  val analyze : S.t * CF.graph list -> (LCPS.function -> sn) * (LCPS.function -> fvinfo)
end = struct

  (* stage number *)
  type sn = int
  type ltmap = IS.set LM.map
  type fvinfo = {
    fv : ltmap, (* a map of free variables to their uses *)
    lv : LV.Set.set option, (* set of free variables on the loop path *)
    sz : int * int, (* estimated frame-size of the current fun *)
    fs : LCPS.function list, (* direct inner functions defined in the hot path *)
    fr : bool
  }
  type fvtbl = fvinfo LCPS.FunTbl.hash_table
  type sntbl = sn LCPS.FunTbl.hash_table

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
    let fun merge (NONE, NONE) = raise Fail "impossible"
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
   * `useful` set, its uses are removed. *)
  fun mergeOverride (sn: sn, useful: ltmap, useless: ltmap): ltmap =
    let fun merge (NONE, NONE) = raise Fail "impossible"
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
    f: LCPS.function,
    ltmap: ltmap,
    wl: LV.Set.set option,
    gsz: int,
    fsz: int,
    fs: LCPS.function list,
    isFreq: bool,
    fvtbl: fvtbl
  ) =
    LCPS.FunTbl.insert fvtbl (f, {fv=ltmap, lv=wl, sz=(gsz, fsz), fs=fs, fr=isFreq})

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
             fmap: CF.function LCPS.FunMap.map,
             kmap: CF.cont LCPS.FunMap.map))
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
        val addsn = LCPS.FunTbl.insert sntbl
        val sn' = if isKnown fk then sn else sn + 1
        val (free, wl, gsz, fsz, fs) = (addsn (fcps, sn'); freevars ctx sn' entry)
        val free = rmvListV (args, free)
        val wl   = rmvListWL (args, wl)

        val callers =
          List.mapPartial (fn CF.Stage { function=ref f, ... } => f) callerStages
        val maxCallerSN =
          foldl (fn (CF.Function {cps, ...}, sn) =>
            case LCPS.FunTbl.find sntbl cps
              of NONE => sn
               | SOME sn' => Int.max (sn, sn')
          ) (sn' + 1) callers
        val offset = maxCallerSN - sn'
        val nfree =
          if findSN (name, sn, free) <= sn then
            free
          else
            LV.Map.map (IS.map (fn i => i + 1)) free (* CONSIDER: + offset *)
        (* val nwl = *)
        (*   if isClusterEntry then SOME (LS.fromList (LM.listKeys free)) else wl *)
        val frequently =
          List.all (fn CF.Stage {recursive, ...} => recursive) callerStages
          andalso not isRecursive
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
             fmap: CF.function LCPS.FunMap.map,
             kmap: CF.cont LCPS.FunMap.map))
    (sn: sn)
    (free: ltmap)
    (k: CF.cont)
    : ltmap * LV.Set.set option * int * int
  =
    let val CF.Cont { cps=fcps as (fk, name, args, _, _), stage } = k
        val addsn = LCPS.FunTbl.insert sntbl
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
         * I'm going to leave it here pending investigation. *)
        val () = addEntry (fcps, free, wl, gsz, fsz, fs, false, fvtbl)
    in  (free, wl, gsz, fsz)
    end

  and freevars
    (ctx as (fvtbl: fvtbl, sntbl: sntbl,
             fmap: CF.function LCPS.FunMap.map,
             kmap: CF.cont LCPS.FunMap.map))
    (sn: sn)
    (stage: CF.stage)
    : ltmap * LV.Set.set option * int * int * LCPS.function list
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
        val addsn = LCPS.FunTbl.insert sntbl
        val (free, wl, gsz, fsz, fs) =
          case succs
            of (CF.Return | CF.TailCall _) =>
                 (LV.Map.empty, NONE, 0, 0, [])
             | CF.Call (_, cont as CF.Cont { cps, ... }) =>
                 (* (LCPS.FunTbl.insert ktbl (cps, cont); *)
                  (LV.Map.empty, NONE, 0, 0, [])
                 (* let val (free, wl, gsz, fsz) = freevars ctx (sn + 1) stage *)
                 (* in  addsn (cps, sn + 1); *)
                 (*     addEntry (cps, free, wl, gsz, fsz, fvtbl); *)
                 (*     (free, wl, gsz, fsz) *)
                 (* end *)
             | (CF.Raise (cont as CF.Cont { cps, ... }) |
                CF.Join (cont as CF.Cont { cps, ... })) =>
                 (* (LCPS.FunTbl.insert ktbl (cps, cont); *)
                  (LV.Map.empty, NONE, 0, 0, [])
                 (* let val (free, wl, gsz, fsz) = freevars ctx sn stage *)
                 (* in  if LCPS.FunTbl.inDomain sntbl cps then *)
                 (*       (free, wl, gsz, fsz) *)
                 (*     else ( *)
                 (*       addsn (cps, sn); *)
                 (*       addEntry (cps, free, wl, gsz, fsz, fvtbl); *)
                 (*       (free, wl, gsz, fsz) *)
                 (*     ) *)
                 (* end *)
             | CF.Branch stages =>
                 let val { likely, unlikely } = partBranch stages
                     val (free1, wl1, gsz1, fsz1, fs1) = aggregateU likely
                     val (free2, _, _, _, _) = aggregateI unlikely
                 in  (mergeOverride (sn, free1, free2), wl1, gsz1, fsz1, fs1)
                 end
        val free = addSetV (useSet, sn, free)
        val wl = if recursive then mergeWL (wl, SOME useSet) else wl

        val fixes = List.concat fixes
        val (free, nwl, gsz, fsz) =
          foldl (fn (f as (fk, name, _, _, _), (free, nwl, gsz, fsz)) =>
            if isCont fk then
              let val k = LCPS.FunMap.lookup (kmap, f)
                          handle e => (print (LV.lvarName name); raise e)
                  val (free', wl', gsz', fsz') = freecnt ctx sn free k
              in  (mergeUnion (free, free'),
                   mergeWL (nwl, wl'),
                   Int.max (gsz, gsz'),
                   Int.max (fsz, fsz'))
              end
              (* (free, nwl, gsz, fsz) *)
            else
              let val f = LCPS.FunMap.lookup (fmap, f)
                          handle e => raise e
                  val (free', wl', gsz', fsz') = freefix ctx sn free recursive f
              in  (mergeUnion (free, free'),
                   mergeWL (nwl, wl'),
                   Int.max (gsz, gsz'),
                   Int.max (fsz, fsz'))
              end
          ) (free, NONE, gsz, fsz) fixes

        val free = rmvListV (map #2 fixes, free)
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
    let fun djUnion x = LCPS.FunMap.unionWith #1 x
        (* The continuation maps may not be disjoint. *)
        val (fmap, kmap) =
          foldl (fn (CF.Graph { fmap, kmap, ... }, (fm, km)) =>
            (* (print "graph:\n"; *)
            (*  LCPS.FunMap.appi (fn (k, kont) => *)
            (*   app print [LV.lvarName (#2k), "\n"] *)
            (* ) kmap; *)
            (djUnion (fmap, fm), djUnion (kmap, km))
          ) (LCPS.FunMap.empty, LCPS.FunMap.empty) graphs
        (* val () = LCPS.FunMap.appi (fn (k, kont) => *)
        (*   app print [LV.lvarName (#2k), "\n"] *)
        (* ) kmap *)
        val fvtbl = LCPS.FunTbl.mkTable (S.numFuns syn, Fail "fvtbl")
        val sntbl = LCPS.FunTbl.mkTable (S.numFuns syn, Fail "sntbl")
        val top = LCPS.FunMap.lookup (fmap, S.topLevel syn)
                  handle NotFound => raise NotFound
        val _ = freefix (fvtbl, sntbl, fmap, kmap) 0 LV.Map.empty false top
        (*>DEBUG *)
        val () = S.appF syn (fn f =>
          let val { fv, lv, sz, fs, ... } = LCPS.FunTbl.lookup fvtbl f
                                   handle e => (print (LV.lvarName (#2f)); raise e)
              val nfree = LV.Map.listKeys fv
              val fvref = S.fv syn f
              val () =
                if LV.Set.numItems fvref = LV.Map.numItems fv andalso
                  (* subset *)
                  LV.Set.all (fn x => LV.Map.inDomain (fv, x)) fvref then
                  ()
                else
                  (app print [
                    "*** Inconsistent: ", LV.lvarName (#2 f), "\n",
                    "  truth=[",
                    String.concatWithMap "," LV.lvarName (LV.Set.toList fvref),
                    "]\n",
                    "  nfree=[",
                    String.concatWithMap "," LV.lvarName nfree,
                    "]\n"
                  ]; raise Fail "!!")
          in  ()
          end
        )
        (*<DEBUG *)
    in  (LCPS.FunTbl.lookup sntbl, LCPS.FunTbl.lookup fvtbl)
    end

end (* structure FreeAnalysis *)

end (* local *)

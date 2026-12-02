(* decide-closure.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Decide a closure representation (see decision.sml) for each function.
 *)

local

(* synonyms *)
structure LV   = LambdaVar
structure LCPS = LabelledCPS
structure LM   = LV.Map
structure LS   = LV.Set
structure D    = ClosureDecision
structure S    = SyntacticInfo
structure SM   = D.SlotMap
structure SS   = D.SlotSet
structure EM   = D.EnvID.Map
structure ES   = D.EnvID.Set
structure CGoptions = Control.CG
structure WC   = WebConvention
structure IS   = IntRedBlackSet

(* stage number *)
type snum = int
(* lifetime *)
type ltset = IS.set
(* free variable with fut and lut *)
type vnum = CPS.lvar * ltset
(* lifetime map *)
type ltmap = ltset LM.map
(* free variable info *)
type fvinfo = {
  fv: ltmap, lv : CPS.lvar list option, sz : int * int, fs: LCPS.function list,
  fr: bool
}

(** [partitionMap f lst] returns a pair [(left, right)] where
 *    left  = [ y | f(x) = SOME y for x in lst]
 *    right = [ x | f(x) = NONE   for x in lst] *)
fun partitionMap f xs =
  let fun go ([], left, right) = (rev left, rev right)
        | go (x :: xs, left, right) =
            (case f x
               of SOME v => go (xs, v :: left, right)
                | NONE   => go (xs, left, x :: right))
  in  go (xs, [], [])
  end
val _ = partitionMap : ('a -> 'b option) -> 'a list -> 'b list * 'a list

(** [cut (n, lst)] removes the first n elements in [lst] if lst has at least n
 * elements; otherwise, it returns an empty list *)
fun cut (n, []) = []
  | cut (n, l as (_::r)) = if n <= 0 then l else cut (n - 1, r)
val _ = cut : int * 'a list -> 'a list

(** A bogus type, indicating a universal ML value *)
val bogusTy = CPSUtil.BOGt

(** A bogus continuation type *)
val bogusCNTty = CPS.CNTt []

val clean =
  List.filter (fn (D.NullGP | D.NullFP | D.Code _) => false | _ => true)
val _ = clean : D.slot list -> D.slot list

val getvars = List.mapPartial (fn CPS.VAR x => SOME x | _ => NONE)
val _ = getvars : CPS.value list -> CPS.lvar list

val mergeLT = IS.union
val _ = mergeLT : ltset * ltset -> ltset

val mergeV = LM.unionWith mergeLT
val _ = mergeV : ltmap * ltmap -> ltmap

val insert = LM.insertWith mergeLT
fun addOneV ((v, ltset), map) = insert (map, v, ltset)
val _ = addOneV : vnum * ltmap -> ltmap

fun fromListV lst = foldl addOneV LM.empty lst
val _ = fromListV : vnum list -> ltmap

fun futlut ltset = (IS.minItem ltset, IS.maxItem ltset)
val _ = futlut : ltset -> int * int

fun futOf ltset = IS.minItem ltset
val _ = futOf : ltset -> int

fun lutOf ltset = IS.maxItem ltset
val _ = lutOf : ltset -> int

fun partitionV pred ltmap =
  LM.foldli (fn (key, value, (left, right)) =>
    if pred key then
      (LM.insert (left, key, value), right)
    else
      (left, LM.insert (right, key, value))
  ) (LM.empty, LM.empty) ltmap

fun removeV (vl, ltmap) = LM.filteri (fn (v, _) => not (LS.member (vl, v))) ltmap
val _ = removeV : LS.set * ltmap -> ltmap

fun partBindings (fl: LCPS.function list) =
  let fun h((fe as (CPS.ESCAPE,_,_,_,_))::r,el,kl,rl,cl,jl) =
                                              h(r,fe::el,kl,rl,cl,jl)
        | h((fe as (CPS.KNOWN,_,_,_,_))::r,el,kl,rl,cl,jl) =
                                              h(r,el,fe::kl,rl,cl,jl)
        | h((fe as (CPS.KNOWN_REC,_,_,_,_))::r,el,kl,rl,cl,jl) =
                                              h(r,el,fe::kl,fe::rl,cl,jl)
        | h((fe as (CPS.CONT,_,_,_,_))::r,el,kl,rl,cl,jl) =
                                              h(r,el,kl,rl,fe::cl,jl)
        | h((fe as (CPS.KNOWN_CONT,_,_,_,_))::r,el,kl,rl,cl,jl) =
                                              h(r,el,kl,rl,fe::cl,fe::jl)
        | h((fe as (CPS.KNOWN_TAIL,_,_,_,_))::r,el,kl,rl,cl,jl) =
                                              h(r,el,fe::kl,rl,cl,jl)
        | h(_::r,el,kl,rl,cl,jl) = raise Fail "partBindings in closure phase 231"
        | h([],el,kl,rl,cl,jl) =
            { escapeB=el, knownB=kl, recB=rl, contB=cl, jumpB=jl }
  in  h(fl,[],[],[],[],[])
  end

(* retrieve the lifetime of a variable *)
val getVN = LM.find
val _ = getVN : ltmap * CPS.lvar -> ltset option

fun isFloatTy (CPS.FLTt _) = true
  | isFloatTy _ = false

fun isUntaggedIntTy (CPS.NUMt { tag, ... }) = not tag
  | isUntaggedIntTy _ = false

fun isMLTy ty = not (isFloatTy ty) andalso not (isUntaggedIntTy ty)

fun isMLSlot (D.Var (_, ty)) = isMLTy ty
  | isMLSlot (D.Expand (_, _, ty)) = isMLTy ty
  | isMLSlot D.NullGP = true
  | isMLSlot D.NullFP = false
  | isMLSlot _ = true

fun isFltSlot (D.Var (_, ty)) = isFloatTy ty
  | isFltSlot (D.Expand (_, _, ty)) = isFloatTy ty
  | isFltSlot D.NullGP = false
  | isFltSlot D.NullFP = true
  | isFltSlot _ = false

fun isEnv (D.EnvID e) = SOME e
  | isEnv (D.ExpandAny _) = raise Fail "unresolved expand-any"
  | isEnv _ = NONE

fun isSmallObj (CPS.FLTt _) = true
  | isSmallObj (CPS.NUMt{sz, tag}) = tag
  | isSmallObj _ = false

fun convArity (WC.Boxed _) = (1, 0)
  | convArity (WC.Spread { needscode, slots }) =
      let val (fps, gps) = List.partition isFloatTy slots
      in  if needscode then
            (1 + length gps, length fps)
          else
            (length gps, length fps)
      end
  | convArity WC.FirstOrder = raise Fail "first order as an argument"

(* reglimit *)
fun numgp (webconvV: LV.lvar -> WC.t) =
  let fun num (m, x::xs, CPS.CNTt _::tys) =
            num (m - #1 (convArity (webconvV x)), xs, tys)
        | num (m, x::xs, ty::tys) =
            if isFloatTy ty then num (m, xs, tys) else num (m - 1, xs, tys)
        | num (m, [], []) = m
        | num ((_, [], _) | (_, _, [])) = raise Fail "unequal args tys"
  in  num
  end

fun numfp (webconvV: LV.lvar -> WC.t) =
  let fun num (m, x::xs, CPS.CNTt _::tys) =
            num (m - #2 (convArity (webconvV x)), xs, tys)
        | num (m, x::xs, ty::tys) =
            if isFloatTy ty then num (m - 1, xs, tys) else num (m, xs, tys)
        | num (m, [], []) = m
        | num ((_, [], _) | (_, _, [])) = raise Fail "unequal args tys"
  in  num
  end

(****************************************************************************
 * True free variables and slots                                            *
 ****************************************************************************)

type ltmap' = ltset SM.map
type vnum' = D.slot * ltset

val mergeS = SM.unionWith mergeLT
val _ = mergeS : ltmap' * ltmap' -> ltmap'

val insertS = SM.insertWith mergeLT
fun addOneS ((s, ltset), map) = insertS (map, s, ltset)
val _ = addOneS : (D.slot * ltset) * ltmap' -> ltmap'

fun addS (vl, ltset, ltmap) =
  foldl (fn (x, ltmap) => addOneS ((x, ltset), ltmap)) ltmap vl
val _ = addS : D.slot list * ltset * ltmap' -> ltmap'

fun addS' (vl, ltset, ltmap) =
  SS.foldl (fn (x, ltmap) => addOneS ((x, ltset), ltmap)) ltmap vl
val _ = addS' : SS.set * ltset * ltmap' -> ltmap'

fun insertListS (lst, ltmap) = foldl addOneS ltmap lst
val _ = insertListS : vnum' list * ltmap' -> ltmap'

val listS = SM.listItemsi
val _ = listS : ltmap' -> vnum' list

fun fromListS lst = insertListS (lst, SM.empty)
val _ = fromListS : vnum' list -> ltmap'

fun partitionS pred ltmap =
  SM.foldli (fn (key, value, (left, right)) =>
    if pred (key, value) then
      (SM.insert (left, key, value), right)
    else
      (left, SM.insert (right, key, value))
  ) (SM.empty, SM.empty) ltmap
val _ = partitionS : (D.slot * ltset -> bool) -> ltmap' -> ltmap' * ltmap'

fun removeS (vl, ltmap) =
  let fun remove (v, ltmap) =
        (case SM.findAndRemove (ltmap, v)
           of SOME (ltmap, _) => ltmap
            | NONE => ltmap)
  in  foldl remove ltmap vl
  end
val _ = removeS : D.slot list * ltmap' -> ltmap'

fun removeS' (vl, ltmap) = SM.filteri (fn (v, _) => not (SS.member (vl, v))) ltmap
val _ = removeS' : SS.set * ltmap' -> ltmap'

fun accumS (vl, ltmap) =
  let fun go (v, (vs, all)) =
        case SM.find (ltmap, v)
          of SOME set => (v :: vs, IS.union (all, set))
           | NONE => (vs, all)
  in  foldr go ([], IS.empty) vl
  end
val _ = accumS : D.slot list * ltmap' -> D.slot list * ltset

fun accumAll ltmap =
  let fun go (v, set, (vs, all)) = (v :: vs, IS.union (all, set))
  in  SM.foldri go ([], IS.empty) ltmap
  end
val _ = accumAll : ltmap' -> D.slot list * ltset

fun calleeSaves (v, ty, conv, includeCode) =
  case conv
    of WC.Spread { needscode=true, slots } =>
        if includeCode then
          D.Var (v, ty) :: List.mapi (fn (i, ty) => D.Expand (v, i, ty)) slots
        else
          List.mapi (fn (i, ty) => D.Expand (v, i, ty)) slots
     | WC.Spread { needscode=false, slots } =>
        List.mapi (fn (i, ty) => D.Expand (v, i, ty)) slots
     | _ => raise Fail "No callee save for continuation web?"

fun freeAnalysis (
  free: ltmap,
  syn: S.t,
  webconvV: LV.lvar -> WC.t,
  D.T { repr, allo, heap }
) : ltmap' * ltmap' =
  let fun getSlots v =
        (case (S.knownFun syn v, S.typeof syn v)
           of (SOME f, _) =>
                let val D.Closure {code, env} = LCPS.FunMap.lookup (repr, f)
                in  case env
                      of D.Boxed e => [D.EnvID e]
                       | D.FlatAny _ => raise Fail "not used"
                       | D.Flat slots => clean slots
                end
            | (NONE, ty as CPS.CNTt _) => calleeSaves (v, ty, webconvV v, true)
            | (NONE, CPS.FUNt) => [D.Var (v, bogusTy)] (* this is a closure *)
            | (NONE, ty) => [D.Var (v, ty)])

      fun collect (v, ltset, (gpfree, fpfree)) =
        let val slots = getSlots v
            val (fpSlots, gpSlots) = List.partition isFltSlot slots
        in  (addS (gpSlots, ltset, gpfree), addS (fpSlots, ltset, fpfree))
        end
  in  LM.foldli collect (SM.empty, SM.empty) free
  end

(****************************************************************************
 * Logging facilities                                                       *
 ****************************************************************************)
fun LOG f = if !CGoptions.comment then (f (); ()) else ()
fun LOG _ = ()
val say  = Control.Print.say
  : string -> unit
val say' = app say
  : string list -> unit
fun sayln lst = (say' lst; say "\n")
fun saylist p l = (app (fn x => (say " "; p x)) l; say "\n")
fun saylist' l = say (String.concatWith "," l)
val _ = sayln : string list -> unit
val _ = saylist : ('a -> unit) -> 'a list -> unit
val _ = saylist' : string list -> unit

val iStr = Int.toString
  : int -> string
val uStr = (String.concatWithMap "," iStr) o IS.toList
  : ltset -> string
val vStr = LV.lvarName
  : CPS.lvar -> string

val sayV = say o vStr
  : CPS.lvar -> unit
val sayVs = saylist sayV
  : CPS.lvar list -> unit
fun sayFV (v, use) = say' ["(", vStr v, ", ", uStr use, ")"]
val _ = sayFV
  : vnum -> unit
val sayFVs = saylist sayFV
  : vnum list -> unit
val sayVal = say o PPCps.value2str
  : CPS.value -> unit
val sayVals = saylist sayVal
  : CPS.value list -> unit

fun nl () = (say "\n"; ())
val _ = nl
  : unit -> unit

val sayF = sayV o (#2: LCPS.function -> CPS.lvar)
  : LCPS.function -> unit
val sayFs = saylist sayF
  : LCPS.function list -> unit
val sayVSet = sayVs o LS.toList
  : LS.set -> unit
val sayFVMap = nl o LM.appi (fn (v, u) => (say " "; sayFV (v, u)))
  : ltmap -> unit

fun saySl (v, uses) =
  say' ["(", D.slotToString v, ", ", uStr uses, ")"]
val _ = saySl
  : vnum' -> unit
val saySls = saylist saySl
  : vnum' list -> unit
val saySls' = saylist (say o D.slotToString)
  : D.slot list -> unit
val saySlSet = saySls' o SS.toList
  : SS.set -> unit
val saySlMap = nl o SM.appi (fn (s, u) => (say " "; saySl (s, u)))
  : ltmap' -> unit


(****************************************************************************
 * Spilling                                                                 *
 ****************************************************************************)

(* give each slot a LV representation; roughly the order of how old impl
 * generates *)
fun slotRepr (D.EnvID env)  = (1, D.EnvID.unwrap env, 0)
  | slotRepr (D.Var (v, CPS.CNTt _)) = (1, v, 0)
  | slotRepr (D.Var (v, _)) = (0, v, 0)
  | slotRepr (D.Expand (v, i, _)) = (1, v, i + 1)
  | slotRepr (D.ExpandAny _) = raise Fail "unused"
  | slotRepr (D.Code (_, f, _, _, _)) = (0, f, 0)
  | slotRepr D.NullGP = raise Fail "nullgp in record"
  | slotRepr D.NullFP = raise Fail "nullfp in record"

(* sort by fut, if tied maintain input order. This function is used in
 * merging overlapping intervals *)
fun sortfut0 lst =
  ListMergeSort.sort (fn ((_, i), (_, j)) => (futOf i > futOf j)) lst
val _ = sortfut0 : vnum' list -> vnum' list

(* sort by lud, if tied maintain input order. This function is used in
 * creating shareable records when heap-allocating a closure. (Records are
 * grouped by their luds.) *)
fun sortlud0 lst =
  ListMergeSort.sort (fn ((_, i), (_, j)) => (lutOf i > lutOf j)) lst
val _ = sortlud0 : vnum' list -> vnum' list

(* sort by lud, breaking ties by fud. This function is used to determine what
 * free variables of a known function are lifted/spread when we run out of
 * registers. *)
fun sortlud1 lst =
  let fun ludfud ((_, use1), (_, use2)) =
        let val (m, i) = futlut use1 and (n, j) = futlut use2
        in  (i > j) orelse ((i = j) andalso (m > n))
        end
  in  ListMergeSort.sort ludfud lst
  end
val _ = sortlud1 : vnum' list -> vnum' list

(* find the bandwidth of the inner function *)
fun innerBandwidth (
  innerConvs: WC.t list,
  defaultGP, defaultFP
): (int * int) option =
  let fun bandwidth (WC.Boxed _) = SOME (defaultGP, defaultFP)
        | bandwidth WC.FirstOrder = NONE
        | bandwidth (WC.Spread { slots, ... }) =
            let val (gps, fps) = List.partition isMLTy slots
            in  SOME (length gps, length fps)
            end
      fun collect (conv, NONE) = bandwidth conv
        | collect (conv, prev as SOME (gp, fp)) =
            case bandwidth conv
              of SOME (gp', fp') => SOME (Int.min (gp, gp'), Int.min (fp, fp'))
               | NONE => prev
  in  foldl collect NONE innerConvs
  end

(* sort two slots lexicographically. This mimics how the old closure conversion
 * would order the slots. *)
fun lexiLT (s1: D.slot, s2: D.slot): bool =
  let val (t1, r1, i1) = slotRepr s1 and (t2, r2, i2) = slotRepr s2
  in  if t1 = t2 then
        if LV.same (r1, r2) then
            i1 < i2
        else
            LV.< (r1, r2)
      else
        t1 < t2
  end

(* sortlud2 is used to determine what goes in the callee-save registers. It
 * implements the following rules (in decreasing precedence):
 *   1. prefer lower lut
 *   2. prefer lower fut
 *   3. prefer variables already in registers (`vl`)
 *   4. prefer variables generated in closure conversion (env and CSs)
 *   5. prefer env
 *   6. prefer bigger number of CS (e.g. CS_3 > CS_2)
 *
 * In the old implementation, rules 5 and 6 are slighly different. After rules
 * 1--3, it simply prefers variables with a bigger LVar number. Since the
 * variables generated in the closure conversion always have a bigger LVar
 * number, Rule 4 is the same. But between envs and callee-saves, it prefers
 * whichever is generated more recently (i.e. closer to the current program
 * point). I don't fully understand the implication of this.
 *
 * This function is mysterious and important. Perturbing the preferences results
 * in about 0.02 swing in runtime speed-up, and picking what goes in the
 * callee-save registers has downstream effects on closure decisions.
 *)
fun sortlud2 (l, vl) =
  let fun numeric (s, uses) =
        let val (m, i) = futlut uses
        in  if SS.member (vl, s) then
              (* i * 1000 + m * 10 *)
              i * 1000 + m * 10
            else
              (* i * 1000 + m * 10 + 1 *)
              i * 1000 + m * 10 + 1
        end
      fun worse ((_, num1, s1), (_, num2, s2)) =
        if num1 = num2 then
          lexiLT (s1, s2)
        else
          num1 > num2
      val l = map (fn (triple as (v, _)) => (triple, numeric triple, v)) l
  in  map #1 (ListMergeSort.sort worse l)
  end
val _ = sortlud2 : vnum' list * SS.set -> vnum' list

fun sortlud3 (l, vl, sn) =
  let
      (* val window = 3 *)
      (* val far    = window + 1 *)
      (* val short  = window - 1 *)
      fun numeric (s, uses) =
        let val (m, i) = futlut uses
        in  if SS.member (vl, s) then
              m * 1000 + i * 10
            else
              m * 1000 + i * 10 + 1
        end
      fun profile (vnum as (v, uses)) =
        let val remain = lutOf uses - sn + 1(* life remaining -- how soon to die *)
            (* val nextuse = *)
            (*   case IS.find (fn s => s >= sn) uses *)
            (*     of NONE => raise Fail "not live in current SN" *)
            (*      | SOME s => s *)
            (* val gap = nextuse - sn *)
            (* val freq = IS.foldl (fn (s, count) => *)
            (*   if sn <= s andalso s <= sn + window then *)
            (*     count + 1 *)
            (*   else *)
            (*     count *)
            (* ) 0 uses *)
            (* val inreg = SS.member (vl, v) *)
            val density = real (IS.numItems uses) / real remain
            val density = if density <= 0.7 then 0.0 else (
              LOG (fn()=>(
              say "#uses: "; say (iStr (IS.numItems uses)); say " #remain: ";
              say (iStr remain); nl();
              say "density: "; saySl vnum;
              say (Real.fmt (StringCvt.FIX (SOME 3)) density);
              nl()));
              density
            )
        in  (vnum, density, numeric (v, uses), v)
        end
      (* fun worseb ((true, true) | (false, false)) = NONE *)
      (*   | worseb (true, false) = SOME true *)
      (*   | worseb (false, true) = SOME false *)
      fun worse ((_, density1: real, num1: int, v1), (_, density2, num2, v2)) =
        if Real.== (density1, density2) then
          if num1 = num2 then
            lexiLT (v1, v2)
          else
            num1 > num2
        else
          density1 < density2
      val l = map profile l
  in  map #1 (ListMergeSort.sort worse l)
  end
val _ = sortlud3 : vnum' list * SS.set * snum -> vnum' list

(* Give the set of slots a canonical order, roughly in the order of how the old
 * code generates names *)
fun sortslots (slots: SS.set) : D.slot list =
  let fun gt (s1, s2) =
        let val (t1, r1, i1) = slotRepr s1 and (t2, r2, i2) = slotRepr s2
        in  if t1 = t2 then
              if LV.same (r1, r2) then
                i1 > i2
              else
                LV.> (r1, r2)
            else
              t1 > t2
        end
      val slots = SS.toList slots
  in  ListMergeSort.sort gt slots
  end

(* cut out the first n elements, returns both the selected and the rest *)
fun partvnum (l, n) =
  let fun go (vl, [], n) = (vl, [])
        | go (vl, s as ((a, _) :: r), n) =
            if n <= 0 then (vl, s) else go (SS.add (vl, a), r, n - 1)
  in  go (SS.empty, l, n)
  end
val _ = partvnum : vnum' list * int -> SS.set * vnum' list


(* pick `n` elements from `free` to insert into `vbase`, and put the rest in
 * `sbase` *)
fun spillFree (free, n, vbase, sbase) =
  let val len = SM.numItems free
      val free = listS free
  in  if len <= n then
        (SS.addList (vbase, map #1 free), sbase)
      else
        let val (nfree, nspill) = partvnum (sortlud1 free, n)
        in  (SS.union (nfree, vbase), insertListS (nspill, sbase))
        end
  end
val _ = spillFree : ltmap' * int * SS.set * ltmap' -> SS.set * ltmap'

(****************************************************************************
 * Closure sharing                                                          *
 ****************************************************************************)
(* `allReachable (heap, slots)` simply calculates all slots that are reachable
 * from `slots`, including `slots` and intermediate `EnvID` slots. *)
fun allReachable (heap, slots) : SS.set =
  let fun scanReachable ([], reachable) = reachable
        | scanReachable ((slot as D.EnvID e) :: todos, reachable) =
            let val slots =
                  (case EM.lookup (heap, e)
                     of D.Record (slots, _) => slots
                      | D.RawBlock (slots, _) => slots)
            in  scanReachable (
                  slots @ todos, SS.add (reachable, slot)
                )
            end
        | scanReachable ((D.NullGP|D.NullFP) :: todos, reachable) =
            scanReachable (todos, reachable)
        | scanReachable (slot :: todos, reachable) =
            scanReachable (todos, SS.add (reachable, slot))
  in  scanReachable (slots, SS.empty)
  end

(* `allReachableCores (heap, slots)` is a subset of `allReachable (heap, slots)`
 * that excludes the intermediary `EnvID` and small objects. In other words, it
 * is the non-small-object leaves of the reachable graph. This set represents
 * what is kept alive by the `slots` and is used to determine if a record is
 * safe (for space) to share. *)
fun allReachableCores (heap, slots) : SS.set =
  let fun scanReachable ([], reachable) = reachable
        | scanReachable ((slot as D.EnvID e) :: todos, reachable) =
            let val slots =
                  (case EM.lookup (heap, e)
                     of D.Record (slots, _) => slots
                      | D.RawBlock (slots, _) => slots)
            in  scanReachable (slots @ todos, reachable)
            end
        | scanReachable ((D.Code _ | D.NullGP | D.NullFP) :: todos, reachable) =
            scanReachable (todos, reachable)
        | scanReachable ((slot as (D.Var (_, ty) | D.Expand (_, _, ty))) :: todos, reachable) =
            if isSmallObj ty then
              scanReachable (todos, reachable)
            else
              scanReachable (todos, SS.add (reachable, slot))
        | scanReachable (D.ExpandAny _ :: todos, reachable) =
            raise Fail "not used"
  in  scanReachable (slots, SS.empty)
  end

(* the order of returned closures are in BFS order *)
fun fetchSafeRecords (heap, lives, fetchUpTo, slots: D.slot list)
  : (D.EnvID.t * D.object) list =
  let val (envs, _) = partitionMap isEnv slots
      (* FIXME: do it without sort *)
      fun sort (result: (int * (D.EnvID.t * D.object)) list) =
        let fun gt ((i1, _), (i2, _)) = i1 > i2
        in  map #2 (ListMergeSort.sort gt result)
        end
      fun scanReachable ([], seen, result) = sort result
        | scanReachable ((depth, e) :: todos, seen, result) =
            if ES.member (seen, e) then
              scanReachable (todos, seen, result)
            else
              let val seen = ES.add (seen, e)
                  val record = EM.lookup (heap, e)
                  val slots =
                    (case record
                       of D.Record (slots, _) => slots
                        | D.RawBlock (slots, _) => slots)
                  val (envs, _) = partitionMap isEnv slots
                  fun isSafeForSpace slots =
                    let val reachable = allReachableCores (heap, slots)
                        val _ = LOG(fn() => (
                          say "all reachable: "; saySlSet reachable
                        ))
                    in  SS.isSubset (reachable, lives)
                    end
                  val _ = LOG(fn()=> (
                    say "all lives: "; saySlSet lives;
                    say " slots: "; saySls' slots))
                  val result =
                    if isSafeForSpace slots
                      then ((depth, (e, record)) :: result)
                      else result
              in  if depth < fetchUpTo then
                    scanReachable (
                      map (fn e => (depth + 1, e)) envs @ todos,
                      seen,
                      result
                    )
                  else
                    scanReachable (todos, seen, result)
              end
  in  scanReachable (map (fn e => (0, e)) envs, ES.empty, [])
  end

(* sort a list of records based on their names; in keeping with old impl *)
fun sortClist (clist: (D.EnvID.t * 'a) list): (D.EnvID.t * 'a) list =
  let fun gt ((env1, _), (env2, _)) =
        LV.> (D.EnvID.unwrap env1, D.EnvID.unwrap env2)
  in  ListMergeSort.sort gt clist
  end

fun fetchClosures (
  D.T { allo, repr, heap },
  closures: D.closure list,
  lives: SS.set
) =
  let val lives = allReachable (heap, SS.toList lives)
      val parentSlots =
        foldl (fn (D.Closure {env, ...}, slots) =>
          (case env
             of D.Boxed e => D.EnvID e :: slots
              | D.Flat s  => s @ slots
              | D.FlatAny _ => raise Fail "not used")
        ) [] closures
      val _ = LOG(fn()=> (
        say "all lives: "; saySlSet lives;
        say "parentSlots: "; saySls' parentSlots))
      val records = fetchSafeRecords (heap, lives, 4, parentSlots)
      fun fblock (_, D.RawBlock _) = true
        | fblock (_, D.Record   _) = false
      val (fpRecords, gpRecords) = List.partition fblock records
  in  (fpRecords, gpRecords)
  end

fun fetchFree (heap, env: D.EnvID.t, obj: D.object, NONE: int option) =
      (case obj
         of D.Record (slots, _) =>
              SS.add (allReachable (heap, slots), D.EnvID env)
          | D.RawBlock (slots, _) =>
              SS.fromList (D.EnvID env :: slots))
  | fetchFree (heap, env, obj, SOME n) =
      if n <= 0 then
        SS.singleton (D.EnvID env)
      else
        let fun go (D.EnvID env, set) =
                  let val obj = EM.lookup (heap, env)
                  in  SS.union (fetchFree (heap, env, obj, SOME (n - 1)), set)
                  end
              | go ((D.NullGP | D.NullFP | D.Code _), set) = set
              | go (slot, set) = SS.add (set, slot)
        in  case obj
              of D.Record (slots, _) =>
                   foldl go (SS.singleton (D.EnvID env)) slots
               | D.RawBlock (slots, _) =>
                   SS.fromList (D.EnvID env :: slots)
        end

fun finalStage (free: ltmap, sn: snum): bool =
  LM.all (fn uses => lutOf uses <= sn) free

fun shortenFree (
  gpfree: ltmap',
  fpfree: ltmap',
  clist: (D.EnvID.t * SS.set) list
) =
  if SM.isEmpty gpfree andalso SM.isEmpty fpfree then
    (gpfree, fpfree)
  else
    let fun go ((env, free), l) =
          if SM.inDomain (gpfree, D.EnvID env) then
            SS.union (l, SS.subtract (free, D.EnvID env))
          else
            l
        val all = foldr go SS.empty clist
    in  (removeS' (all, gpfree), removeS' (all, fpfree))
    end

fun thinFree (
  free: ltmap',
  len: int,
  closures: (D.EnvID.t * D.object * SS.set) list,
  limit: int
) =
  let fun contrib (set: SS.set) =
        let fun go (s, (cover, nUseful, nUseless)) =
              if SM.inDomain (free, s) then
                (s :: cover, nUseful + 1, nUseless)
              else
                (cover, nUseful, nUseless + 1)
        in  foldr go ([], 0, 0) (SS.toList set)
        end
      fun score (env, _, set) =
        let val (cover, nUseful, nUseless) = contrib set
        in  if nUseful < limit then
              NONE
            else
              SOME (env, cover, nUseful * 10000 - nUseless)
        end
      fun isWorse ((_, _, score1), (_, _, score2)) = score1 < score2
      fun pick ([], chosen, remain, nRemain) = (chosen, remain)
        | pick ((env, cover, _) :: candidates, chosen, remain, nRemain) =
            if nRemain < limit then
              (chosen, remain)
            else
              let val (cover, use) = accumS (cover, remain)
                  val nCover = length cover
              in  if nCover < limit then
                    pick (candidates, chosen, remain, nRemain)
                  else
                    pick (candidates, addOneS ((D.EnvID env, use), chosen),
                          removeS (cover, remain), nRemain - nCover)
              end
      val scored = List.mapPartial score closures
      val scored = ListMergeSort.sort isWorse scored
  in  pick (scored, SM.empty, free, len)
  end

fun thinFpFree (free: ltmap', closures: (D.EnvID.t * D.object * SS.set) list) =
  thinFree (free, SM.numItems free, closures, 1)

fun thinGpFree (free: ltmap', closures: (D.EnvID.t * D.object * SS.set) list) =
  let val len = SM.numItems free
      val (spill, free) =
        if len <= 1 then
          (SM.empty, free)
        else
          thinFree (free, len, closures, Int.min (3, len))
  in  mergeS (spill, free)
  end

(* all-or-nothing thinning -- find one closure that covers all the free
 * variables. If there are multiple, pick the smallest. *)
fun thinAll (free: ltmap', closures: (D.EnvID.t * SS.set) list, sn: int) =
  case SM.numItems free
    of (0|1) => free
     | _ =>
         let val fv = SS.fromList (SM.listKeys free)
             fun scan ((env, content), (picked, size)) =
               if not (SS.isSubset (fv, content)) then
                 (picked, size)
               else
                 let val sz = SS.numItems (SS.difference (content, fv))
                 in  if sz < size then
                       (SOME env, sz)
                     else
                       (picked, size)
                 end
             val (picked, _) = foldr scan (NONE, 100000) closures
         in  case picked
               of NONE => free
                | SOME u => SM.singleton (D.EnvID u, IS.singleton sn)
         end

(****************************************************************************
 * Facilities for callee-save registers                                     *
 ****************************************************************************)

(* make an initial register assignment by removing anything in `regs` that is
 * not live and ensuring that are exactly `size` registers *)
fun mkbase (regs: D.slot list, live: SS.set, null: D.slot, size: int) =
  let fun go (n as (D.NullGP|D.NullFP), (regs, src)) = (n :: regs, src)
        | go (slot, (regs, src)) =
            if SS.member (live, slot) then
              (slot :: regs, SS.add (src, slot))
            else
              (null :: regs, src)
      fun ensureSz (n, []) = List.tabulate (n, fn _ => null)
        | ensureSz (0, n) = []
        | ensureSz (n, x :: xs) = x :: ensureSz (n - 1, xs)
  in  foldr go ([], SS.empty) (ensureSz (size, regs))
  end

(* filter out values in the `base` registers that are not in `values`, but we
 * allow up to `extra` irrelevant values in the base. *)
fun modifybase (base: D.slot list, values: SS.set, null: D.slot, extra: int) =
  let fun go (n as (D.NullGP|D.NullFP), (base, remain, extra)) =
            (n :: base, remain, extra)
        | go (slot, (base, remain, extra)) =
            if SS.member (values, slot) then
              (slot :: base, SS.subtract (remain, slot), extra)
            else if extra > 0 then
              (* allowing irrelevant values in base up to `extra` *)
              (slot :: base, remain, extra - 1)
            else
              (null :: base, remain, extra)
  in  foldr go ([], values, extra) base
  end

(* insert `values` into `base`. `base` must have enough D.Null's for values *)
fun fillbase (base: D.slot list, values: SS.set) =
  let fun scan (base, [], result) = revAppend (result, base)
        | scan ((D.NullGP|D.NullFP) :: base, slot :: values, result) =
            scan (base, values, slot :: result)
        | scan (slot :: base, values, result) =
            scan (base, values, slot :: result)
        | scan ([], _, _) = raise Fail "fillbase not enough slots"
  in  scan (base, sortslots values, [])
  end

(* `partnull base` returns (left, right) such that left ends with one Null and
 * right are all Nulls, and left @ right = base. *)
fun partnull (base: D.slot list) =
  let fun scan ([], _) = raise Fail "partnull no empty slots"
        | scan ((n as (D.NullGP|D.NullFP)) :: base, head) =
            (rev (n :: head), base)
        | scan (slot :: base, head) = scan (base, slot :: head)
  in  scan (base, [])
  end

(****************************************************************************
 * Closure construction                                                     *
 ****************************************************************************)
fun insertEnv (heap: D.heap, env: D.EnvID.t, content: D.slot list): D.heap =
  let fun part ((D.NullGP|D.NullFP) :: content, gp, ut, fp, envs, exps) =
            raise Fail "null in record"
        | part ((slot as D.Var (_, ty)) :: content, gp, ut, fp, envs, exps) =
            if isMLTy ty then
              part (content, slot :: gp, ut, fp, envs, exps)
            else if isFloatTy ty then
              part (content, gp, ut, slot :: fp, envs, exps)
            else if isUntaggedIntTy ty then
              part (content, gp, slot :: ut, fp, envs, exps)
            else
              raise Fail "impossible"
        | part ((slot as D.Expand (_, _, ty)) :: content, gp, ut, fp, envs, exps) =
            if isMLTy ty then
              part (content, gp, ut, fp, envs, slot :: exps)
            else if isFloatTy ty then
              part (content, gp, ut, slot :: fp, envs, exps)
            else if isUntaggedIntTy ty then
              part (content, gp, slot :: ut, fp, envs, exps)
            else
              raise Fail "impossible"
        | part ((slot as D.EnvID _) :: content, gp, ut, fp, envs, exps) =
            part (content, gp, ut, fp, slot :: envs, exps)
        | part (slot :: content, gp, ut, fp, envs, exps) =
            part (content, slot :: gp, ut, fp, envs, exps)
        | part ([], gp, ut, fp, envs, exps) =
            (rev gp, rev ut, rev fp, rev envs, rev exps)

      val object =
        case part (content, [], [], [], [], [])
          of (gp, [], [], envs, exps) => D.Record (gp @ exps @ envs, false)
           | ([], vars, [], [], []) => D.RawBlock (vars, CPS.RK_RAWBLOCK)
           | ([], [], vars, [], []) => D.RawBlock (vars, CPS.RK_RAW64BLOCK)
           | _ => raise Fail "mixed record"

  in  EM.insert (heap, env, object)
  end

fun partLayer (content: ltmap', closures: (D.EnvID.t * SS.set) list)
  : ltmap' * (D.EnvID.t * SS.set) list =
  let fun findReuse (set, (env, content) :: rest) = (
            LOG (fn () => (
              say "  findReuse: looking "; say (D.EnvID.toString env); say " ... "
            ));
            if SS.isSubset (set, content) then
              (LOG (fn () => say "hit\n"); SOME env)
            else
              (LOG (fn () => say "miss\n"); findReuse (set, rest))
          )
        | findReuse (set, []) =
          (LOG (fn () => say "  findReuse: NONE\n"); NONE)

      fun isTooSmall n = n <= 2

      (* Closure sharing works by grouping by their luts. The luts are processed
       * in ascending order, and we process as follows:
       *   1. firstLayer stops at the first increase in lud; everything in the
       *      firstLayer are included directly.
       *   2. layer groups the rest of the values by their lud.
       *   3. enterGroup records a group if there are at least 3 elements.
       *)
      fun firstLayer ((v, uses)::rest, curr, topFV) =
            let val i = lutOf uses
            in  if i = curr then
                  firstLayer (rest, curr, SM.insert (topFV, v, uses))
                else
                  layer (rest, i, [(v, uses)], topFV, [])
            end
        | firstLayer ([], curr, topFV) = (topFV, [])
      and layer ([], currlut, currFV, topFV, groups) =
            enterGroup (currFV, topFV, groups)
        | layer ((v, uses) :: rest, currlut, currFV, topFV, groups) =
            let val i = lutOf uses
            in  if i = currlut then
                  layer (rest, currlut, (v, uses) :: currFV, topFV, groups)
                else
                  let val (topFV, groups) = enterGroup (currFV, topFV, groups)
                  in  layer (rest, i, [(v, uses)], topFV, groups)
                  end
            end
      and enterGroup ([], topFV, groups) = raise Fail "impossible"
        | enterGroup (fvs, topFV, groups) =
            if isTooSmall (length fvs) then (* too small *)
              (foldl SM.insert' topFV fvs, groups)
            else
              let val (fvkeys, fvlts) = ListPair.unzip fvs
                  val fvkeys = SS.fromList fvkeys
                  val fvlt = foldl mergeLT IS.empty fvlts
              in  case findReuse (fvkeys, closures)
                    of NONE =>
                         let val env = D.EnvID.new ()
                         in  (SM.insert (topFV, D.EnvID env, fvlt),
                              (env, fvkeys) :: groups)
                         end
                     | SOME env =>
                         (SM.insert (topFV, D.EnvID env, fvlt), groups)
              end
      (* fun toOld (v, set) = (v, futOf set, lutOf set) *)
      val (topFV, groups) =
        case sortlud0 (listS content)
          of [] => (SM.empty, [])
           | lst as ((_, uses)::_) => firstLayer (lst, lutOf uses, SM.empty)
      val () = LOG(fn()=>
        case groups
          of [] => ()
           | _  =>
              (say "*** sharing triggered: \n";
               say "  FV:"; saySlMap topFV;
               say "  Gr:"; saylist (saySlSet o #2) groups))
  in  (topFV, groups)
  end

fun buildLayer0 (topFV: ltmap', groups: (D.EnvID.t * SS.set) list)
  : D.slot list * (D.EnvID.t * SS.set) list =
  (SM.listKeys topFV, groups)

fun buildLayer (topFV: ltmap', groups: (D.EnvID.t * SS.set) list)
  : D.slot list * (D.EnvID.t * SS.set) list =
  let fun mergeOverlap ([], curr, currLut, intervals) = curr :: intervals
        | mergeOverlap ((v, uses)::rest, curr, currlut, intervals) =
            let val (fut, lut) = futlut uses
            in  if fut <= currlut then
                  mergeOverlap (rest, v :: curr, Int.max (lut, currlut), intervals)
                else
                  mergeOverlap (rest, [v], lut, curr :: intervals)
            end
      val intervals : D.slot list list =
        case sortfut0 (listS topFV)
          of [] => []
           | (v, uses)::rest => mergeOverlap (rest, [v], lutOf uses, [])

      val () = LOG(fn()=>(
        say "Heap:\n";
        saySlMap topFV;
        say "intervals:\n";
        saylist (fn lst => (say " "; saySls' lst)) intervals
      ))

      fun isTooSmall n = n <= 1

      fun nest ([], groups) = ([], rev groups)
        | nest ([itv], groups) = (itv, rev groups)
        | nest (itv::next::rest, groups) =
            if isTooSmall (length itv) then
              nest ((itv @ next)::rest, groups)
            else
              let val env = D.EnvID.new ()
                  val itv = SS.fromList itv
              in  nest ((D.EnvID env :: next)::rest, (env, itv) :: groups)
              end

      val (topFV, groups') = nest (intervals, [])
      val () = LOG(fn()=>(
        say "topFV:\n";
        saySls' topFV;
        say "lut groups:\n";
        saylist (fn (env, lst) => (say " "; say (D.EnvID.toString env);
                                   say ": "; saySlSet lst)) groups;
        say "nest groups:\n";
        saylist (fn (env, lst) => (say " "; say (D.EnvID.toString env);
                                   say ": "; saySlSet lst)) groups'
      ))

  in  (rev topFV, groups@groups')
  end

(* build a closure; layering by lut *)
fun closureBoxed (
  alloc: D.EnvID.t list,
  heap: D.heap,
  functions: (LCPS.function * WC.t) list,
  content: ltmap',
  closures: (D.EnvID.t * SS.set) list
) : D.slot option * (LCPS.function * D.closure) list * D.EnvID.t list * D.heap =
  let val name = D.EnvID.new () (* reserve a name for this closure; in keeping
                                 * with old closure *)
      val (topFV, groups) = partLayer (content, closures)
      val (topFV, groups) = buildLayer (topFV, groups)
      val (alloc, heap) = foldl (fn ((env, content), (alloc, heap)) =>
        (env :: alloc, insertEnv (heap, env, sortslots content))
      ) (alloc, heap) groups
      fun construct' (env, fv, alloc, heap) =
         let val alloc = env :: alloc
             val heap  = insertEnv (heap, env, fv)
         in  (env, alloc, heap)
         end
      fun construct (fv, alloc, heap) =
        construct' (D.EnvID.new (), fv, alloc, heap)
      (* the freeAnalysis function is not expecting this to be a `Flat`.
       * When user function spreading is implemented, this can be further
       * optimized by removing singleton allocation *)
      fun closure (f, conv, env: D.EnvID.t) =
        if WC.needscode conv then
          D.Closure {code=D.SelectFrom { env=0, selects=[0] }, env=D.Boxed env}
        else
          D.Closure {code=D.KnownPointer f, env=D.Boxed env}
      fun prependCP (f, conv, slots) =
        if WC.needscode conv then D.Code f :: slots else slots
      fun constructFlex (f, c, sharedEnv: D.slot option, alloc, heap) =
        case (WC.needscode c, sharedEnv)
          of (false, SOME (D.EnvID envID)) =>
               (* When we don't need a code and the sharedEnv is already a Box,
                * there is no need to allocate a separate record. *)
               let val closure =
                     D.Closure {code=D.KnownPointer f, env=D.Boxed envID}
               in  (closure, alloc, heap)
               end
           | _ =>
               (* When we need a code pointer or the sharedEnv is a lone slot,
                * we actually need a separate record for this.
                *
                * FIXME: this case can be optimized when Flat for user function
                * is implemented. *)
               let val slot = case sharedEnv of NONE => [] | SOME s => [s]
                   val (envID, alloc, heap) =
                     construct (prependCP (f, c, slot), alloc, heap)
               in  (closure (f, c, envID), alloc, heap)
               end
  in case functions
       of [] => (* Just a naked record since there are no escaping functions in
                 * this FIX *)
            let val (envID, alloc, heap) = construct' (name, topFV, alloc, heap)
            in  (SOME (D.EnvID envID), [], alloc, heap)
            end
        | [(f, conv)] =>
            let val topFV = prependCP (f, conv, topFV)
                val (envID, alloc, heap) = construct' (name, topFV, alloc, heap)
            in  (SOME (D.EnvID envID), [(f, closure (f, conv, envID))], alloc, heap)
            end
        | _ => (* mutually recursive *)
            let val (sharedEnv, alloc, heap) =
                  case topFV
                    of [] => (NONE, alloc, heap)
                     | [v] => (SOME v, alloc, heap)
                     | _ =>
                         let val (envID, alloc, heap) =
                               construct' (name, topFV, alloc, heap)
                         in  (SOME (D.EnvID envID), alloc, heap)
                         end
                val (closures, alloc, heap) =
                  foldr (fn ((f, c), (closures, alloc, heap)) =>
                    let val (closure, alloc, heap) =
                          constructFlex (f, c, sharedEnv, alloc, heap)
                    in  ((f, closure) :: closures, alloc, heap)
                    end
                  ) ([], alloc, heap) functions
            in  (sharedEnv, closures, alloc, heap)
            end
  end

in (* local *)

functor DecideClosureFn(MachSpec: MACH_SPEC) :> sig
  val decide : LabelledCPS.function
             * S.t
             * Web.ctx
             * (LCPS.function -> snum)   (* stage number *)
             * (LCPS.function -> fvinfo) (* free variable *)
             * (LCPS.function -> bool)   (* is known function? *)
             * (Web.t -> WebConvention.t)
             -> ClosureDecision.t
end = struct
  val maxgpregs = MachSpec.numRegs
  val maxfpregs = MachSpec.numFloatRegs - 2 (* save 2 as temps *)
  val numCSgpregs = MachSpec.numCalleeSaves
  val numCSfpregs = MachSpec.numFloatCalleeSaves
  val unboxedfloat = MachSpec.unboxedFloats
  val spillAreaSz = MachSpec.spillAreaSz

  val round1cs = false

  fun makeEnv (
    dec as D.T { repr, allo, heap },
    syn       : S.t,
    web       : Web.ctx,
    group     : Group.t,
    bindings  : LCPS.function list,     (* functions in the same FIX *)
    parentSN  : snum,                   (* stage number of enclosing function *)
    parentCSg : D.slot list,            (* general-purpose callee saves *)
    parentCSf : D.slot list,            (* floating-point callee saves *)
    returnCNT : CPS.lvar option,        (* return continuation of enclosing *)
    closures  : D.closure list,         (* closures that are in scope *)
    stageNum  : LCPS.function -> snum,  (* get stage number of a function *)
    freevars  : LCPS.function -> fvinfo,(* get free vars of a functino *)
    isKnownF  : LCPS.function -> bool,  (* if a function is KNOWN (but not
                                           KNOWN_TAIL or KNOWN_REC) *)
    webconv   : Web.t -> WebConvention.t (* spreading decision *)
  ) : D.closure list * D.t =
    let val _ = LOG (fn()=> (
          say "BEGINNING.\nFunctions: ";
          sayFs bindings;
          say "Current cont: ";
          (case returnCNT of NONE => say "None" | SOME x => sayV x);
          say "\n";
          say "parent CSg: "; saySls' parentCSg;
          say "parent CSf: "; saySls' parentCSf;
          say "closures: "; saylist (say o D.closureToS) closures;
          say "\n"))

        (* fun arityW (w: Web.t): int = *)
        (*   case spread (Web.id w) *)
        (*     of Arity.One => 1 *)
        (*      | Arity.Fixed n => n *)
        (*      | Arity.Any _ => raise Fail "ArityV: Any" *)

        fun webconvV (v: LV.lvar): WC.t =
          case Web.webOfVar (web, v)
            of NONE =>
                 (case S.typeof syn v
                    of CPS.CNTt _ => WC.stdcnt numCSgpregs
                     | _ => WC.stdfun)
             | SOME w => webconv w

        fun webconvF (f: LCPS.function): WC.t = webconv (Web.webOfFun (web, f))

        (* partition bindings into different kinds *)
        val {escapeB, knownB, recB, contB, jumpB} = partBindings bindings

        (* names of escaping functions in this FIX *)
        val escapeV = LS.fromList (map #2 escapeB)
        (* names of known functions in this FIX *)
        val knownV  = LS.fromList (map #2 knownB)
        fun isKnownV v = LS.member (knownV, v)

        val (fixKind, currReturn) =
          case (escapeB, knownB, contB, recB, jumpB)
            of ([], _, [], _, [])     => (CPS.KNOWN, returnCNT)
             | ([], [], [v], [], [_]) => (CPS.KNOWN_CONT, SOME (#2 v))
             | ([], [], [v], [], [])  => (CPS.CONT, SOME (#2 v))
             | (_, _, [], _, [])      => (CPS.ESCAPE, returnCNT)
             | _ => raise Fail "assumption violation"

        (********************************************************************
         * Initial processing of known functions                            *
         ********************************************************************)
        val knownB  =
          map (fn f =>
            let val {fv=fv, lv=loopFV, sz=frameSz, fs=fs, fr=_} = freevars f
                val fv = fv and loopFV = Option.map LS.fromList loopFV
                val (knownFV, otherFV) = partitionV isKnownV fv
            in  { f=f, knownFV=knownFV, otherFV=otherFV, loopFV=loopFV,
                  frameSz=frameSz, innerFs=fs }
            end
          ) knownB
        val _ = knownB : {
          f: LCPS.function,     (* this function *)
          knownFV: ltmap,       (* FV that is a known function in this FIX *)
          otherFV: ltmap,       (* other FV *)
          loopFV: LS.set option,(* FV used in a loop path *)
                                (* Invariants: knownFV and otherFV are disjoint.
                                 * loopFV is a subset of knownFV union otherFV.
                                 *)
          frameSz: int * int,
          innerFs: LCPS.function list
        } list

        (* The reference implementation has an additional step that calculates
         * the closure of known functions for each function in this FIX. Since
         * the upstream has the fix-fix pass, this step is redundant because all
         * functions in a FIX necessarily call each other. *)

        (* Compute the closure of the set of free variables *)
        val knownB =
          let val (allKnownFV, allOtherFV) =
                foldl (fn ({knownFV, otherFV, ...}, (allKnownFV, allOtherFV)) =>
                  (mergeV (knownFV, allKnownFV), mergeV (otherFV, allOtherFV))
                ) (LM.empty, LM.empty) knownB
              val _ = LOG(fn()=>(
                say "allKnownFV: "; sayFVMap allKnownFV; say "\n";
                say "allOtherFV: "; sayFVMap allOtherFV; say "\n"
              ))

              (* adjust the lifetime of all FV *)
              val allOtherFV =
                foldl (fn ({f, otherFV, ...}, allOtherFV) =>
                  (case getVN (allKnownFV, #2 f)
                     of NONE => allOtherFV
                      | SOME set =>
                          mergeV (
                            LM.map (fn set' => IS.union (set', set)) otherFV,
                            allOtherFV
                          ))
                ) allOtherFV knownB
          in  map (fn {f, knownFV, otherFV, loopFV, frameSz, innerFs} =>
                {f=f, knownFV=allKnownFV, otherFV=allOtherFV, loopFV=loopFV,
                 frameSz=frameSz, innerFs=innerFs}
              ) knownB
          end

          val _ = LOG(fn() => (say "*** Free variables of known functions:\n";
             app (fn {f, knownFV, otherFV, loopFV, frameSz, innerFs} =>
               (say "  f="; sayF f; say "\n";
                say "  loop="; (case loopFV of SOME vs => sayVSet vs
                                             | NONE => say "NONE\n");
                say "  known="; sayFVMap knownFV;
                say "  other="; sayFVMap otherFV;
                say "  frameSz="; sayln ["(", iStr (#1 frameSz), ",",
                iStr (#2 frameSz), ")"]; say "\n";
                say "  innerFs="; sayFs innerFs; say "\n"
             )) knownB))

          (* Calculate closure obligations *)
          val (knownB, isRecursive) = foldr
            (fn (x as {f, knownFV, otherFV, loopFV, frameSz, innerFs}, (acc, isRec)) =>
              let val free = removeV (escapeV, otherFV)
                  val callEsc = (LM.numItems otherFV) <> (LM.numItems free)
                                (* whether f calls escaping functions *)

                  val tailReturn =
                    case (#1 f, returnCNT)
                      of (CPS.KNOWN_TAIL, SOME z) =>
                           (* KNOWN_TAIL functions are ``contified'' user
                            * functions, which do not take a continuation as
                            * arguments but instead capture it as a free
                            * variable to return. *)
                           if LM.inDomain (free, z) then returnCNT else NONE
                       | _ => NONE

                  (* find out the true set of free variables *)
                  val (gpfree, fpfree) =
                    freeAnalysis (free, syn, webconvV, dec)

                  val _ = LOG(fn() => (
                    say "*** Current Known Free Slots: ";
                    say "  gpfree="; saySlMap gpfree;
                    say "  fpfree="; saySlMap fpfree
                  ))

                  (* for KNOWN_TAIL, the callee-save must stay in registers *)
                  val (returnCSg, returnCSf)  =
                    case tailReturn
                      of NONE => (SS.empty, SS.empty)
                       | SOME k =>
                           let val conv = webconvV k
                               val ty = S.typeof syn k
                               val cs = calleeSaves (k, ty, conv, false)
                               val (csf, csg) = List.partition isFltSlot cs
                               val (szg, szf) = frameSz
                           in  (SS.fromList (cut (szg, csg)),
                                SS.fromList (cut (szf, csf)))
                           end
                  val gpfree = removeS' (returnCSg, gpfree)
                  val fpfree = removeS' (returnCSf, fpfree)

                  (* the stage number of the current function *)
                  val sn = stageNum f
                  fun deeplut (_, set) = lutOf set > sn
                  fun deepfut (_, set) = futOf set > sn

                  val _ = LOG(fn () => (say "*** Current Stage Number: ";
                    say (iStr sn); say "\n";
                    say "gpfree: "; saySlMap gpfree;
                    say "fpfree: "; saySlMap fpfree;
                    say "returnCSg: "; saySlSet returnCSg;
                    say "returnCSf: "; saySlSet returnCSf
                  ))

                  (* for recursive functions, spill things that are not used
                   * immediately *)
                  val ((gpspill, gpfree), (fpspill, fpfree), isRec) =
                    case loopFV
                      of SOME _ =>
                           let fun var v = D.Var (v, S.typeof syn v)
                               fun reach (slot, _, reachable) =
                                 case slot
                                   of D.EnvID env =>
                                        (case EM.lookup (heap, env)
                                           of D.Record (slots, _) =>
                                                SS.union (reachable,
                                                  allReachable (heap, slots))
                                            | D.RawBlock (slots, _) =>
                                                SS.addList (reachable, slots))
                                    | _ => reachable
                               (* one-level thinning *)
                               val () = LOG(fn() => (
                                 say "reachable: ";
                                 saySlSet (SM.foldli reach SS.empty gpfree);
                                 say "gpfree: ";
                                 saySlMap gpfree
                               ))
                               val gpfree = removeS' (
                                 SM.foldli reach SS.empty gpfree, gpfree
                               )
                               val () = LOG(fn() => (
                                 say "after a level of thinning: ";
                                 saySlMap gpfree
                               ))
                               (* CONSIDER: find the optimum number of spill *)
                               val gpfreePart =
                                 if SM.numItems gpfree < numCSgpregs then
                                   (* If the free variables fits entirely in the
                                    * callee-save, then it is a good idea to
                                    * spread it. *)
                                   (SM.empty, gpfree)
                                 else
                                   partitionS deeplut gpfree
                           in  (gpfreePart, partitionS deeplut fpfree, true)
                           end
                       | NONE =>
                           if isKnownF f then
                             (* if the function is free in some function and it
                              * is not recursive, spill everything *)
                             ((gpfree, SM.empty), (fpfree, SM.empty), isRec)
                           else
                             (partitionS deepfut gpfree,
                              partitionS deepfut fpfree,
                              isRec)
                  val _ = LOG(fn() => (
                    say "*** Current Spilled Known Free Variables: ";
                    saySlMap gpspill; say "\n"))

                  (* set the register limits *)
                  val (gpmax, fpmax) = (maxgpregs, maxfpregs) (* reglimit *)

                  (* check if spreaded FP free variables fit *)
                  val fpavail = Int.min (numfp webconvV (maxfpregs - 1, #3 f, #4 f), fpmax)
                                - SS.numItems returnCSf
                  val (fpfree, fpspill) =
                    spillFree (fpfree, fpavail, returnCSf, fpspill)

                  (* check if spreaded GP free variables fit *)
                  val gpavail = Int.min (numgp webconvV (maxgpregs - 1, #3 f, #4 f), gpmax)
                                - SS.numItems returnCSg
                  val (gpfree, gpspill) =
                    spillFree (gpfree, gpavail, returnCSg, gpspill)

                  val _ = LOG(fn() => (say "*** Final known frag alloc: \n";
                    say "gpavail:"; say (iStr gpavail); say "\n";
                    say "fpavail:"; say (iStr fpavail); say "\n";
                    say "gpfree:"; saySlSet gpfree;
                    say "gpspill:"; saySlMap gpspill;
                    say "fpfree:"; saySlSet fpfree;
                    say "fpspill:"; saySlMap fpspill; say "\n"))

              in  if SM.isEmpty gpspill andalso SM.isEmpty fpspill then
                    ({f=f, gpfree=gpfree, fpfree=fpfree, gpspill=gpspill,
                      fpspill=fpspill, callEsc=callEsc, sn=sn}::acc, isRec)
                  else
                    ({f=f, gpfree=gpfree, fpfree=fpfree, gpspill=gpspill,
                      fpspill=fpspill, callEsc=true, sn=sn}::acc, isRec)
              end
          ) ([], false) knownB (* end foldl *)
        val _ = knownB : {
          f: LCPS.function,
          gpfree: SS.set,   (* general-purpose FV that should be spreaded *)
          gpspill: ltmap',  (* general-purpose FV that should be spilled *)
          fpfree: SS.set,
          fpspill: ltmap',
          callEsc: bool,    (* a mysterious flag that seems to have something to
                             * do with calling escaping functions *)
          sn: snum          (* the stage number of this function *)
        } list

        val (knownB, gpcollected, fpcollected) =
          let val anyC = List.exists (fn {callEsc, ...} => callEsc) knownB
              fun collect ({f, gpfree, gpspill, fpfree, fpspill, callEsc, sn},
                           (acc, gp, fp)) =
                ({f=f, gpfree=gpfree, gpspill=gpspill, fpfree=fpfree,
                  fpspill=fpspill, callEsc=anyC, sn=sn}::acc,
                 mergeS (gp, gpspill),
                 mergeS (fp, fpspill))
          in  foldr collect ([], SM.empty, SM.empty) knownB
          end
        val _ = LOG(fn() => (say "*** Known functions processed\n";
          say " gpcollected:"; saySlMap gpcollected; say "\n";
          say " fpcollected:"; saySlMap fpcollected; say "\n"))

        (**********************************************************************
         * Initial processing of escaping functions                           *
         **********************************************************************)

        val _ = LOG(fn() => (say "*** Escaping functions:";
          sayFs escapeB; say "\n"))

        (* get the set of free variables for escaping functions *)
        val (escapeFree, isFrequentlyCalled) =
          let fun collect (f, (escapeFree, isFreq)) =
                let val {fv, fr, ...} = freevars f
                    val sn = stageNum f
                    val freq = fr andalso finalStage (fv, sn)
                    val () = if freq then LOG (fn()=>(
                      say' [LV.lvarName (#2 f), " is compressed\n"]
                    )) else ()
                in (mergeV (fv, escapeFree), isFreq orelse freq)
                end
          in  foldl collect (LM.empty, false) escapeB
          end

        (* get the true set of free variables for escaping functions *)
        val (gpfree, fpfree) =
          let val (knownFV, otherFV) =
                partitionV isKnownV (removeV (escapeV, escapeFree))
              val (gpfree, fpfree) =
                freeAnalysis (otherFV, syn, webconvV, dec)

              val (gpfree, fpfree) =
                foldr (fn ({f, gpfree, fpfree, ...}, (gp, fp)) =>
                  (case getVN (knownFV, #2 f)
                     of NONE => (gp, fp)
                      | SOME set => (addS' (gpfree, set, gp),
                                     addS' (fpfree, set, fp)))
                ) (gpfree, fpfree) knownB
          in  (gpfree, fpfree)
          end

        (* here are all the free variables so far that need to be allocated *)
        val gpcollected = mergeS (gpfree, gpcollected)
        val fpcollected = mergeS (fpfree, fpcollected)

        val _ = LOG(fn() => (say "*** Escaping function processed\n";
          say "gpcollected:"; saySlMap gpcollected;
          say "fpcollected:"; saySlMap fpcollected; say "\n"))

        (**********************************************************************
         * Initial processing of continuations                                *
         **********************************************************************)
        val _ = LOG(fn() => (say "*** Continuations: "; sayFs contB; say "\n"))

        val (contB, contFree, adjustCSg, adjustCSf, magicFlag, contSN) =
          let fun collect (f, (contB, contFree, csg, csf, magic, _)) =
                let val {fv, lv=_, sz=(gsz, _), fs=_, fr=_} = freevars f
                    val sn = stageNum f
                    val (csg, csf, magic) =
                      case #1 f
                        of CPS.KNOWN_CONT =>
                             (if gsz > 0 then (0, 0, false) (* why?? *)
                              else
                                let val (args, tys) = (#3 f, #4 f)
                                    val garity =
                                      numgp webconvV (maxgpregs - 1, args, tys)
                                    val farity =
                                      numfp webconvV (maxfpregs - 1, args, tys)
                                    val gavail = garity - numCSgpregs
                                    val favail = farity - numCSfpregs
                                in  (Int.min (gavail, csg),
                                     Int.min (favail, csf),
                                     false)
                                end)
                         | _ =>
                             let val _ = LOG(fn() => (
                                   say " conv="; say (WC.toString (webconvF f));
                                   say "\n"
                                 ))
                                 val (fpslots, gpslots) =
                                   case webconvF f
                                     of WC.Spread {slots, ...} =>
                                          List.partition isFloatTy slots
                                      | _ => raise Fail "cont no spread?"
                                 val garity = length gpslots
                                 val farity = length fpslots
                                 val gavail = garity - numCSgpregs
                                 val favail = farity - numCSfpregs
                             in  (Int.min (gavail, csg),
                                  Int.min (favail, csf),
                                  sn = (parentSN + 1))
                             end
                in  ({f=f, sn=sn}::contB, mergeV (fv, contFree),
                     csg, csf, magic, SOME sn)
                end
          in  case contB
                of [] => ([], LM.empty, 0, 0, true, NONE)
                 | _ =>
                     foldr collect
                       ([], LM.empty, maxgpregs, maxfpregs, true, NONE)
                       contB
          end
        (* It is unclear to me what magicFlag is supposed to mean. It is only
         * true when the continuation is _not_ a KNOWN_CONT (i.e., joint point)
         * and the continuation's stage number is 1 more than the enclosing
         * function's. This could represent that this is the _first_
         * continuation in the body of a function, but I don't see the
         * significance of it. *)

        val _ = LOG(fn() => (
          say " contFree="; sayFVMap contFree;
          say " adjustCSg="; say (iStr adjustCSg);
          say " adjustCSf="; say (iStr adjustCSf);
          say " magicFlag="; say (if magicFlag then "true" else "false");
          say "\n"))

        (* get the true set of free variables for continuation functions *)
        val (gpcallee, fpcallee) =
          freeAnalysis (contFree, syn, webconvV, dec)

        val _ = LOG(fn() => (
          say " gpcallee="; saySlMap gpcallee;
          say " fpcallee="; saySlMap fpcallee;
          say "\n"))

        (**********************************************************************
         * Gather reachable closures for sharing                              *
         **********************************************************************)

        (* So far, we have gathered the following sets:
         *   - gpfree, fpfree for each KNOWN function: the free variables that
         *     are spread.
         *   - gpcollected, fpcollected: spilled free variables in this FIX,
         *     which include all FV of escaping functions and spilled variables
         *     from KNOWN functions
         *   - gpcallee, fpcallee: all free variables of continuations.
         *
         * Now, we are going to reduce the number of items in the collected,
         * because they have be allocated, and in callee, because callee save
         * registers are scarce resource. *)

        (* get all shareable closures from the enclosing environment, and
         * calculate all reachable values *)
        val (fpclist, gpclist) =
          let val lives =
                SS.fromList (SM.listKeys gpcollected @ SM.listKeys gpcallee)
              val lives =
                case (knownB, escapeB)
                  of ([{gpfree, ...}], []) => SS.union (lives, gpfree)
                   | _ => lives
              val (fpclist, gpclist) = fetchClosures (dec, closures, lives)
              fun cvt (env, obj) = (env, obj, fetchFree (heap, env, obj, NONE))
          in  (map cvt fpclist, map cvt gpclist)
          end

        val lives =
          SS.fromList (map (D.EnvID o #1) gpclist @ map (D.EnvID o #1) fpclist)

        (* initializing callee-save registers by filtering out dead values *)
        val (gpbase, gpsrc) =
          mkbase (parentCSg, SS.addList (lives, SM.listKeys gpcallee),
                  D.NullGP,  numCSgpregs + adjustCSg)
        val (fpbase, fpsrc) =
          mkbase (parentCSf, SS.fromList (SM.listKeys fpcallee),
                  D.NullFP,  numCSfpregs + adjustCSf)

        (* find out what can be covered by available closures *)
        val clist =
          let val cvt =
                case contB
                  of [] =>
                       if isFrequentlyCalled then
                         (fn (env, _, free) => (env, free))
                       else
                         (fn (env, obj, free) =>
                            (env, fetchFree (heap, env, obj, SOME 2)))
                     (* Since user functions are not created frequently, thin
                      * less aggressively *)
                   | _ => (fn (env, _, free) => (env, free))
              val fpclist = map cvt fpclist
              val gpclist = map cvt gpclist
          in  fpclist @ gpclist
          end

        val () = LOG(fn() => (
          say "avail closures:\n";
          saylist (fn (env, _, free) =>
            (say (D.EnvID.toString env); say ": "; saySlSet free
          )) gpclist;
          saylist (fn (env, _, free) =>
            (say (D.EnvID.toString env); say ": "; saySlSet free
          )) fpclist;
          say "\n"
        ))

        (* thinning the set of free variables *)
        val (gpcallee, fpcallee) = shortenFree (gpcallee, fpcallee, clist)
        val (gpcollected, fpcollected) =
          if isRecursive then
            (gpcollected, fpcollected)
           else
             shortenFree (gpcollected, fpcollected, clist)

        val _ = LOG(fn()=> (
          say "*** Ready to allocate\n";
          say "  Base GP environment: "; saySls' gpbase;
          say "  Base FP environment: "; saySls' fpbase;
          say "  gpcallee="; saySlMap gpcallee;
          say "  fpcallee="; saySlMap fpcallee;
          say "  gpcollected="; saySlMap gpcollected;
          say "  fpcollected="; saySlMap fpcollected
        ))

        (**********************************************************************
         * Targeting callee-save registers for continuations                  *
         **********************************************************************)

        (* allocate for FP callee-save registers *)
        val (gpspill, fpspill, fpbase) =
          let val nRequired = SM.numItems fpcallee
              val nAvail    = numCSfpregs + adjustCSf
          in  if nRequired <= nAvail andalso round1cs then
                let val fp = SS.fromList (SM.listKeys fpcallee)
                    val extra = if magicFlag then nAvail - nRequired else 0
                    val (fpbase, remain, _) =
                      modifybase (fpbase, fp, D.NullFP, extra)
                    val fpbase = fillbase (fpbase, remain)
                in  (SM.empty, SM.empty, fpbase)
                end
              else
                let val (gpfree, fpcallee) = thinFpFree (fpcallee, fpclist)
                    val _ = LOG (fn()=> (
                      say " round2 fpcallee="; saySlMap fpcallee;
                      say " fpclist=";
                      saylist (fn (env, _, free) =>
                        (say (D.EnvID.toString env); say " :"; saySlSet free
                      )) fpclist
                    ))
                    val nRequired = SM.numItems fpcallee
                in  if nRequired <= nAvail then
                      let val fp = SS.fromList (SM.listKeys fpcallee)
                          val extra =
                            if magicFlag then nAvail - nRequired else 0
                          val (fpbase, remain, _) =
                            modifybase (fpbase, fp, D.NullFP, extra)
                          val fpbase = fillbase (fpbase, remain)
                      in  (gpfree, SM.empty, fpbase)
                      end
                    else
                      let
                          val fpfree = sortlud2 (listS fpcallee, fpsrc)
                          (* val fpfree = *)
                          (*   sortlud3 (listS fpcallee, fpsrc, valOf contSN) *)
                          val (candidates, rejected) = partvnum (fpfree, nAvail)
                          val (fpbase, selected, _) =
                            modifybase (fpbase, candidates, D.NullFP, 0)
                          val fpbase = fillbase (fpbase, selected)
                      in  (gpfree, fromListS rejected, fpbase)
                      end
                end
          end

        val _ = LOG (fn()=> (
          say "after FP allocation\n gpspill="; saySlMap gpspill;
          say " fpspill="; saySlMap fpspill;
          say " fpbase="; saySls' fpbase
        ))

        (* segregate values *)
        val (gpcallee, utgpcallee) = partitionS (isMLSlot o #1) gpcallee
        val (gpcollected, utgpcollected) =
          partitionS (isMLSlot o #1) gpcollected

        (* collect all the FP free variables and build a closure if needed *)
        val allfpcollected = mergeS (fpspill, fpcollected)
        val (gpspill, gpcollected, fprawblock) =
          if SM.isEmpty allfpcollected then
            (gpspill, gpcollected, NONE)
          else
            let val (gpextra, ufree) = thinFpFree (allfpcollected, fpclist)
                val (gpextra, fprawblock) =
                  if SM.isEmpty ufree then
                    (gpextra, NONE)
                  else
                    let val (_, uses) = accumAll ufree
                        val env = D.EnvID.new ()
                        val gpextra = addOneS ((D.EnvID env, uses), gpextra)
                    in  (gpextra, SOME (env, ufree))
                    end
            in  case fixKind
                  of (CPS.CONT | CPS.KNOWN_CONT) =>
                       (mergeS (gpextra, gpspill), gpcollected, fprawblock)
                  | _ => (gpspill, mergeS (gpextra, gpcollected), fprawblock)
            end

        (* here are everything that should be put in GP callee saves *)
        val gpcallee = mergeS (gpspill, gpcallee)

        (* gpcallee cannot have untagged integers; we filter them out here *)
        val (gpcallee, utrawblock) =
          if SM.isEmpty utgpcallee then
            (gpcallee, NONE)
          else
            let val (_, uses) = accumAll utgpcallee
                val env = D.EnvID.new ()
                val gpcallee = addOneS ((D.EnvID env, uses), gpcallee)
            in  (gpcallee, SOME (env, utgpcallee))
            end

        (* invariant: if gpspill is not empty, gpbase must have a Null *)
        val (gpspill, gpbase) =
          let val nRequired = SM.numItems gpcallee
              val nAvail    = numCSgpregs + adjustCSg
              val _ = LOG (fn()=> (
                say " round1 nRequired="; say (iStr nRequired);
                say " nAvail="; say (iStr nAvail);
                say "\n"
              ))
          in  if nRequired <= nAvail andalso round1cs then
                let val gp = SS.fromList (SM.listKeys gpcallee)
                    val extra = if magicFlag then nAvail - nRequired else 0
                    val (gpbase, remain, _) =
                      modifybase (gpbase, gp, D.NullGP, extra)
                    val gpbase = fillbase (gpbase, remain)
                in  (SM.empty, gpbase)
                end
              else
                let val gpcallee = thinGpFree (gpcallee, gpclist)
                    val nRequired = SM.numItems gpcallee
                    val _ = LOG (fn()=> (
                      say " round2 gpcallee="; saySlMap gpcallee;
                      say " gpclist=";
                      saylist (fn (env, _, free) =>
                        (say (D.EnvID.toString env); say " :"; saySlSet free
                      )) gpclist;
                      say " nRequired="; say (iStr nRequired); say "\n"
                    ))
                in  if nRequired <= nAvail then
                      let val gp = SS.fromList (SM.listKeys gpcallee)
                          val extra =
                            if magicFlag then nAvail - nRequired else 0
                          val (gpbase, remain, _) =
                            modifybase (gpbase, gp, D.NullGP, extra)
                          val gpbase = fillbase (gpbase, remain)
                      in  (SM.empty, gpbase)
                      end
                    else
                      let
                          val gpfree = sortlud2 (listS gpcallee, gpsrc)
                          (* val gpfree = *)
                          (*   sortlud3 (listS gpcallee, gpsrc, valOf contSN) *)
                          val (candidates, rejected) =
                            partvnum (gpfree, nAvail - 1)
                          val (gpbase, remain, _) =
                            modifybase (gpbase, candidates, D.NullGP, 0)
                          (* gpbase has at least one NULL because there are only
                           * (nAvail - 1) candidates *)
                          val (filledBase, emptyBase) = partnull gpbase
                          val emptyBase = fillbase (emptyBase, remain)
                      in  (fromListS rejected, filledBase @ emptyBase)
                      end
                end
          end

        val _ = LOG(fn()=> (
          say "*** callee save registers targetted\n";
          say "  gpbase="; saySls' gpbase; say"\n";
          say "  fpbase="; saySls' fpbase; say"\n"
        ))

        (**********************************************************************
         * Building the closures for all bindings in this FIX                 *
         **********************************************************************)

        (* collected all GP free variables that should be allocated *)
        val gpFree = mergeS (gpspill, gpcollected)
        val (gpFree, utrawblock) =
          case utrawblock
            of NONE =>
                 if SM.isEmpty utgpcollected then
                   (gpFree, utrawblock)
                 else
                   let val env = D.EnvID.new ()
                       val (_, uses) = accumAll utgpcollected
                   in  (addOneS ((D.EnvID env, uses), gpFree),
                        SOME (env, utgpcollected))
                   end
             | SOME (env, set) =>
                 (gpFree, SOME (env, mergeS (set, utgpcollected)))

        val _ = LOG(fn()=> (
          say "*** everything that goes on the heap\n";
          say "  gpFree="; saySlMap gpFree; say"\n";
          say "  fprawblock=";
          (case fprawblock of NONE => say "NONE"
              | SOME (env, content) => (say (D.EnvID.toString env);
                saySlMap content));
          say "\n";
          say "  utrawblock=";
          (case utrawblock of NONE => say "NONE"
              | SOME (env, content) => (say (D.EnvID.toString env);
                saySlMap content));
          say "\n"
        ))

        (* register and allocate the raw blocks; allocate is reversed *)
        val (allocate, heap) =
          let fun alloc (allo, heap, NONE) = (allo, heap)
                | alloc (allo, heap, SOME (env, content)) =
                     (env :: allo, insertEnv (heap, env, SM.listKeys content))
              val (allo, heap) = alloc ([], heap, utrawblock)
              val (allo, heap) = alloc (allo, heap, fprawblock)
          in  (allo, heap)
          end

        (* sharing with enclosing closures; for recursive functions, share only
         * if we don't have to allocate *)
        val (gpFree, clist) =
          if isRecursive then
            (thinAll (gpFree, clist, parentSN), clist)
          else if isFrequentlyCalled then
            (* (thinAll (gpFree, clist, parentSN), clist) *)
            let fun limit (env, obj, free) =
                  (env, obj, fetchFree (heap, env, obj, SOME 2))
            in  (thinGpFree (gpFree, map limit gpclist), [])
            end
          else
            (thinGpFree (gpFree, gpclist), [])

        val _ = LOG(fn()=> (
          say "*** thinned version\n";
          say "  gpFree="; saySlMap gpFree; say"\n"
        ))

        (* actually building closures for spilled vars and escaping functions *)
        val (spilledEnv, escapeClosures, allocate, heap) =
          case (escapeB, listS gpFree)
            of ([], []) => (NONE, [], allocate, heap)
             | ([], [(v, _)]) => (SOME v, [], allocate, heap)
             | _ =>
                 let val functions = map (fn f => (f, webconvF f)) escapeB
                     val (sharedEnv, closures, allocate, heap) =
                       closureBoxed (allocate, heap, functions, gpFree, clist)
                 in  (sharedEnv, closures, allocate, heap)
                 end

        val _ = LOG(fn()=> (
          say "*** spilledEnv\n";
          say "  spilledEnv="; case spilledEnv of NONE => say "NONE" | SOME s =>
          say (D.slotToString s); say"\n"
        ))

        (**********************************************************************
         * Final construction of functions                                    *
         **********************************************************************)
        val knownClosures =
          case spilledEnv
            of NONE =>
                 map (fn {f, gpfree, fpfree, ...} =>
                   (f, D.Closure {
                         code=D.Direct f,
                         env=D.Flat (sortslots gpfree @ sortslots fpfree)
                    })
                  ) knownB
             | SOME env =>
                map (fn {f, gpfree, fpfree, ...} =>
                  (f, D.Closure {
                        code=D.Direct f,
                        env=D.Flat (env :: sortslots gpfree @ sortslots fpfree)
                   })
                 ) knownB
        val contClosures =
          case contB
            of [] => []
             | _ =>
                let val gpbase =
                      case spilledEnv
                        of NONE => gpbase
                         | SOME env => fillbase (gpbase, SS.singleton env)
                    fun construct f =
                      case (#1 f, WC.needscode (webconvF f))
                        of (CPS.CONT, (true|false)) =>
                             D.Closure {
                               code=D.Pointer (#2 f),
                               env=D.Flat (gpbase @ fpbase)
                             }
                         | (CPS.KNOWN_CONT, _) =>
                             D.Closure {
                               code=D.Direct f,
                               env=D.Flat (clean (gpbase @ fpbase))
                             }
                         | _ => raise Fail "not a cont"
                in  map (fn {f, ...} => (f, construct f)) contB
                end
        val closures = knownClosures @ escapeClosures @ contClosures
        val _ = LOG(fn()=> (
          app (fn (f, clo) =>
            (sayF f; say ": "; say (D.closureToS clo); say"\n")
          ) closures))

        val repr = foldl (fn ((f, clo), repr) =>
          LCPS.FunMap.insert (repr, f, clo)
        ) repr closures
        val allo = Group.Map.insert (allo, group, rev allocate)
    in  (map #2 closures, D.T { repr=repr, allo=allo, heap=heap })
    end

  fun decide (cps: LCPS.function, syn, web, snum, nfreevars, ekfuns, webconv) =
    let (* check this *)
        fun ensureCS (gpbase, fpbase) = (gpbase, fpbase)
          (* let fun ensureSz (n, []) = List.tabulate (n, fn _ => D.Null) *)
          (*       | ensureSz (0, n) = [] *)
          (*       | ensureSz (n, x :: xs) = x :: ensureSz (n - 1, xs) *)
          (* in  (ensureSz (numCSgpregs, gpbase), ensureSz (numCSfpregs, fpbase)) *)
          (* end *)
        (* fun ensureCS (gpbase, fpbase) = (gpbase, fpbase) *)
        fun fetchContCS (D.T { repr, ...}, f) =
          case LCPS.FunMap.lookup (repr, f)
            of D.Closure { env=D.Flat slots, ... } =>
                 ensureCS (List.partition isMLSlot slots)
             | _ => raise Fail "fetchCS on non-continuation"
        and fetchUserCS (dec, f as (_, _, v::_, CPS.CNTt _::_,_)) =
              (List.tabulate (numCSgpregs, fn i => D.Expand (v, i, bogusTy)), [])
          | fetchUserCS (dec, f) =
              (case S.binderOf syn f
                 of NONE => raise Fail "fetch to the top?"
                  | SOME g => fetchCS (dec, g))
        and fetchCS (dec, f as (kind, _, _, _, _)) =
          case kind
            of (CPS.CONT|CPS.KNOWN_CONT) => fetchContCS (dec, f)
             | _ => fetchUserCS (dec, f)

        fun fetchUserReturn (f as (_, _, v::_, CPS.CNTt _::_, _)) = SOME v
          | fetchUserReturn f =
              (case S.userBinderOf syn f
                 of NONE => raise Fail "fetch to the top?"
                  | SOME g => fetchUserReturn g)
        fun fetchContReturn f = fetchUserReturn (valOf (S.userBinderOf syn f))
        fun fetchReturn f =
          case #1 f
            of (CPS.CONT|CPS.KNOWN_CONT) => fetchContReturn f
             | _ => fetchUserReturn f

        fun walkF (f as (kind, name, args, tys, body), dec) =
              let val bodySN = snum f
                  val (bodyCSg, bodyCSf) = fetchCS (dec, f)
                  val returnCNT = fetchReturn f
                  val D.T {repr, ...} = dec
                  val closure = LCPS.FunMap.lookup (repr, f)
              in  walkE (dec, body, bodySN, bodyCSg, bodyCSf, returnCNT, [closure])
              end
        and walkE (dec, body, bodySN, bodyCSg, bodyCSf, returnCNT, closures) =
          let fun go cls (LCPS.SELECT (label, idx, arg, x, ty, exp), dec) =
                    go cls (exp, dec)
                | go cls (LCPS.RECORD (label, rk, fields, x, exp), dec) =
                    go cls (exp, dec)
                | go cls (LCPS.OFFSET _, dec) = raise Fail "offset"
                | go cls (LCPS.APP _, dec) = dec
                | go cls (LCPS.FIX (label, functions, exp), dec) =
                    let val (cls', dec) = makeEnv (
                          dec, syn, web, Group.wrap label, functions, bodySN,
                          bodyCSg, bodyCSf, returnCNT, cls, snum,
                          nfreevars, ekfuns, webconv
                        )
                        val _ = LOG(fn() => (
                          say "makeEnv finishes:\n";
                          D.dumpOne (dec, syn, Group.wrap label);
                          say "Current closures:\n";
                          app (fn clo => (say (D.closureToS clo); say "\n"))
                            (cls' @ cls)
                        ))
                        val dec = foldl walkF dec functions
                    in  go (cls' @ cls) (exp, dec)
                    end
                | go cls (LCPS.SWITCH (_, _, _, branches), dec) =
                    foldl (go cls) dec branches
                | go cls (LCPS.BRANCH (_, _, _, _, e1, e2), dec) =
                    let val dec = go cls (e1, dec)
                    in  go cls (e2, dec)
                    end
                | go cls (LCPS.SETTER (_, _, _, exp), dec) =
                    go cls (exp, dec)
                | go cls (LCPS.LOOKER (_, _, _, _, _, exp), dec) =
                    go cls (exp, dec)
                | go cls (LCPS.ARITH (_, _, _, _, _, exp), dec) =
                    go cls (exp, dec)
                | go cls (LCPS.PURE (_, _, _, _, _, exp), dec) =
                    go cls (exp, dec)
                | go cls (LCPS.RCC (_, _, _, _, _, _, exp), dec) =
                    go cls (exp, dec)
          in  go closures (body, dec)
          end
        val initial =
          D.T { repr=LCPS.FunMap.empty, allo=Group.Map.empty, heap=D.EnvID.Map.empty }
        val bodySN = snum cps
        val (bodyCSg, bodyCSf) = fetchCS (initial, cps)
        val returnCNT = fetchReturn cps
    in  walkE (initial, #5 cps, bodySN, bodyCSg, bodyCSf, returnCNT, [])
    end
end

end (* local *)

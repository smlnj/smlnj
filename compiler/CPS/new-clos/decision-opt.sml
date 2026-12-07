(* decide-opt.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Perform some simple optimizations for the decided closure representations.
 * Currently, the only optimization is to eliminate shared closures that are
 * only used once.
 *)

local

fun impossible message =
  ClosureUtil.impossible ("decision-opt", message)

(* synonyms *)
structure LV   = LambdaVar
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
structure W    = Web

type parent = { entries: CPS.FunSet.set, links: ES.set }

fun addEntry (f: CPS.function, {entries, links}: parent): parent =
  { entries=CPS.FunSet.add (entries, f), links=links }

fun addLink (e: D.EnvID.t, {entries, links}: parent): parent =
  { entries=entries, links=ES.add (links, e) }

fun singleEntry (f: CPS.function): parent =
  { entries=CPS.FunSet.singleton f, links=ES.empty }

fun singleLink (e: D.EnvID.t): parent =
  { entries=CPS.FunSet.empty, links=ES.singleton e }

fun insertEntry (f: CPS.function, e: D.EnvID.t, census: parent EM.map)
  : parent EM.map =
  case EM.find (census, e)
    of SOME parent => EM.insert (census, e, addEntry (f, parent))
     | NONE => EM.insert (census, e, singleEntry f)

fun insertLink (from: D.EnvID.t, to: D.EnvID.t, census: parent EM.map)
  : parent EM.map =
  case EM.find (census, to)
    of SOME parent => EM.insert (census, to, addLink (from, parent))
     | NONE => EM.insert (census, to, singleLink from)

val LOG = ClosureUtil.DEBUG
fun say (out, s) = TextIO.output (out, s)
val _ = say : TextIO.outstream * string -> unit
fun say' (out, ss) = app (fn s => say (out, s)) ss

val commaSep = (fn x => String.concatWithMap "," x)

fun sayES (out, es: ES.set) =
  say' (out, ["[", commaSep D.EnvID.toString (ES.toList es), "]"])

fun fstr ((fk, name, _, _, _): CPS.function) =
  concat ["(", PPCps.fkToString fk, ")", LV.lvarName name]

fun sayParent (out, {entries, links}: parent) =
  say' (out, [
    "e=[", commaSep fstr (CPS.FunSet.toList entries), "] ",
    "l=[", commaSep D.EnvID.toString (ES.toList links), "]"
  ])

fun sayUsage (out, usage: parent EM.map) =
  EM.appi (fn (e, p) => (
    say (out, D.EnvID.toString e); say (out, ": ");
    sayParent (out, p); say (out, "\n")
  )) usage

fun roots (D.Boxed e) = [D.EnvID e]
  | roots (D.Flat slots) = slots
  | roots (D.FlatAny _) = raise impossible "decision-opt: FlatAny"

fun slots (D.Record (slots, _)) = slots
  | slots (D.RawBlock _) = []

fun getUsage (repr: D.repr, heap: D.heap): parent EM.map =
  let fun scanClosure (f, D.Closure { env, ... }, (visited, census)) =
            foldl (scanRootSlot f) (visited, census) (roots env)
      and scanRootSlot f (D.EnvID e, (visited, census)) =
            if ES.member (visited, e) then
              (visited, insertEntry (f, e, census))
            else
              foldl (scanLinkSlot e)
                    (ES.add (visited, e), insertEntry (f, e, census))
                    (slots (EM.lookup (heap, e)))
        | scanRootSlot f (_, acc) = acc
      and scanLinkSlot e (D.EnvID e', (visited, census)) =
            if ES.member (visited, e') then
              (visited, insertLink (e, e', census))
            else
              foldl (scanLinkSlot e')
                    (ES.add (visited, e'), insertLink (e, e', census))
                    (slots (EM.lookup (heap, e')))
        | scanLinkSlot e (_, acc) = acc
  in  #2 (CPS.FunMap.foldli scanClosure (ES.empty, EM.empty) repr)
  end

fun findUnderused (usage: parent EM.map): ES.set =
  let val small = 1
      (* Embedding must not change a function's entry environment. Only
       * objects reached through at most one parent, and never used as an
       * entry root, qualify here.
       *)
      fun isUnderused { entries, links } =
        CPS.FunSet.isEmpty entries andalso ES.numItems links <= small
      fun collect (e, usage, set) =
        if isUnderused usage then ES.add (set, e) else set
  in  EM.foldli collect ES.empty usage
  end

fun replaceEnv (env: D.EnvID.t, content: D.slot list) (object: D.object)
  : D.object =
  let fun repl [] = []
        | repl (D.EnvID e :: rest) =
            if D.EnvID.same (e, env) then
              content @ repl rest
            else
              D.EnvID e :: repl rest
        | repl (s :: rest) = s :: repl rest
  in  case object
        of D.RawBlock _ => object
         | D.Record (slots, shr) => D.Record (repl slots, shr)
  end

fun isRawBlock heap e =
  case EM.lookup (heap, e)
    of D.RawBlock _ => true
     | D.Record _ => false

structure EnvSCC = GraphSCCFn(EM.Key)

fun embedUnderused (heap, usage: parent EM.map, underused: ES.set): D.heap =
  let fun follow (e: D.EnvID.t) =
        case EM.find (usage, e)
          of SOME { entries, links } => ES.toList links
           | NONE => raise impossible
               ("embedUnderused: no usage for " ^ D.EnvID.toString e)
      fun removeAndEmbed (e, heap) =
        case EM.findAndRemove (heap, e)
          of SOME (_, D.RawBlock _) => heap
           | SOME (heap, D.Record (slots, _)) =>
               let val replace = replaceEnv (e, slots)
               (* Splice the fields into each parent that held this pointer. *)
               in  foldl (fn (e', heap) =>
                     EM.insert (heap, e', replace (EM.lookup (heap, e')))
                   ) heap (follow e)
               end
           | NONE => raise impossible
               ("embedUnderused: missing environment " ^ D.EnvID.toString e)
      fun embed (EnvSCC.RECURSIVE _, _) = raise impossible
            "embedUnderused: cyclic environment graph"
        | embed (EnvSCC.SIMPLE e, heap: D.heap) =
            if ES.member (underused, e) then removeAndEmbed (e, heap) else heap
      val order = EnvSCC.topOrder' { roots=ES.toList underused, follow=follow }
  in  foldl embed heap order
  end

fun removeAllo (allo, underused) =
  S.Group.Map.map (List.filter (fn e => not (ES.member (underused, e)))) allo

(* An environment used only as a link can sometimes be embedded in its
 * parent instead of allocated separately. The usage census distinguishes
 * entries that require an environment from links in other objects. We
 * process the selected environments through their dependency graph and
 * repair both heap contents and allocation lists.
 *
 * Raw blocks are excluded: flattening them as if they were ordinary records
 * would lose the distinction between their representation and the
 * surrounding record's fields.
 *)
fun flattenUnderusedLink (repr, allo, heap) =
  let val usage = getUsage (repr, heap)
      val () = LOG(fn out => sayUsage (out, usage))
      val underused = ES.filter (not o isRawBlock heap) (findUnderused usage)
      val () = LOG(fn out => (
        say (out, "underused: "); sayES (out, underused); say (out, "\n")))
      val heap = embedUnderused (heap, usage, underused)
      val allo = removeAllo (allo, underused)
  in  (repr, allo, heap)
  end

fun scannull ([], ngp, nfp) = (ngp, nfp)
  | scannull (D.NullGP :: rest, ngp, nfp) = scannull (rest, ngp + 1, nfp)
  | scannull (D.NullFP :: rest, ngp, nfp) = scannull (rest, ngp, nfp + 1)
  | scannull (_ :: rest, ngp, nfp) = scannull (rest, ngp, nfp)

fun countfree (D.Closure { code, env }) =
  case env
    of D.Boxed _ => (0, 0)
     | D.Flat slots => scannull (slots, 0, 0)
     | D.FlatAny _ => raise impossible "unresolved FlatAny environment"

fun commonfree (repr: D.repr, fs: CPS.FunSet.set) =
  CPS.FunSet.foldl (fn (f, (ngp, nfp)) =>
    let val (ngp', nfp') = countfree (CPS.FunMap.lookup (repr, f))
    in  (Int.min (ngp, ngp'), Int.min (nfp, nfp'))
    end
  ) (100000, 100000) fs

fun spreadSharedRecords (repr, allo, heap) =
  let val usage = getUsage (repr, heap)
      val _ = LOG (fn out =>
        EM.appi (fn (e, { entries, links }) =>
          if ES.isEmpty links then
            let val (ngp, nfp) = commonfree (repr, entries)
            in  app (fn s => TextIO.output (out, s)) [
                  "Candidate ", D.EnvID.toString e, " (",
                  Int.toString ngp, ", ", Int.toString nfp, ")\n"
                ]
            end
          else ()
        ) usage)
  in  ()
  end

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

fun isNull (D.NullGP | D.NullFP) = true
  | isNull _ = false

fun countUsed ([], cnt) = cnt
  | countUsed (s :: slots, cnt) =
      if isNull s then countUsed (slots, cnt) else countUsed (slots, cnt + 1)

fun usedSpread (D.Boxed _) = NONE
  | usedSpread (D.Flat slots) =
      let val (mlslots, fpslots) = List.partition isMLSlot slots
      in  SOME (countUsed (mlslots, 0), countUsed (fpslots, 0))
      end
  | usedSpread (D.FlatAny _) = raise impossible
      "unresolved FlatAny environment"

fun totalSpread (D.Boxed _) = NONE
  | totalSpread (D.Flat slots) =
      let val (mlslots, fpslots) = List.partition isMLSlot slots
      in  SOME (length mlslots, length fpslots)
      end
  | totalSpread (D.FlatAny _) = raise impossible
      "unresolved FlatAny environment"

fun mergeCounts (NONE, NONE) = NONE
  | mergeCounts (SOME _, NONE) = raise impossible
      "mergeCounts: inconsistent spread representations"
  | mergeCounts (NONE, SOME _) = raise impossible
      "mergeCounts: inconsistent spread representations"
  | mergeCounts (SOME (gp1, fp1), SOME (gp2, fp2)) =
      SOME (Int.max (gp1, gp2), Int.max (fp1, fp2))

fun shrinkRepr (D.Boxed _, _, _) = raise impossible
  "shrinkRepr: expected a flat environment"
  | shrinkRepr (D.Flat slots, totGP, totFP) =
      let val (mlslots, fpslots) = List.partition isMLSlot slots
      in  D.Flat (List.take (mlslots, totGP) @ List.take (fpslots, totFP))
      end
  | shrinkRepr (D.FlatAny _, _, _) = raise impossible
      "unresolved FlatAny environment"

fun shrinkSlot (uses, oldGP, oldFP, newGP, newFP) =
  let val fpoffset = oldGP - newGP
      val fpbound = oldGP + newFP
  in  fn (slot as D.Expand (v, i, ty)) =>
          if LS.member (uses, v) then
            if isMLTy ty then
              if i >= newGP then
                NONE
              else
                SOME (D.Expand (v, i, ty))
            else (* fp *)
              if i >= fpbound then
                NONE
              else
                SOME (D.Expand (v, i - fpoffset, ty))
          else
            SOME slot
        | slot => SOME slot
  end

fun shrinkWeb (_, w: W.t, (repr, heap)) =
  let val {defs, uses, pollution, ...} = W.content w
      fun maxuse defs =
        let val fst = Vector.sub (defs, 0)
            fun used f =
              let val D.Closure { env, ... } = CPS.FunMap.lookup (repr, f)
              in  usedSpread env
              end
            val max = Vector.foldl (fn (f, cnt) =>
                mergeCounts (used f, cnt)
              ) (used fst) defs
            val tot =
              totalSpread ((fn D.Closure {env, ... } => env) (CPS.FunMap.lookup (repr, fst)))
        in  case (max, tot)
              of (NONE, NONE) => NONE
               | (SOME max, SOME tot) => SOME (max, tot)
               | _ => raise impossible
                   "maxuse: inconsistent spread representations"
        end
      (* fun shrink (oldGP, oldFP, newGP, newFP) = *)
      (*   let val repr = Vector.foldl (fn (f, repr) => *)
      (*           CPS.FunMap.insert (repr, f, shrinkRepr (repr, newGP, newFP)) *)
      (*         ) repr defs *)
      (*       val uses = LS.fromList (Vector.toList uses) *)
      (*   in  ... *)
      (*   end *)
  in  case pollution
        of (W.Escaped | W.Boxed) => (repr, heap)
         | W.Clean =>
             case maxuse defs
               of NONE => (repr, heap)
                | SOME ((usedGP, usedFP), (totGP, totFP)) =>
                    if usedGP < totGP orelse usedFP < totFP then
                      (LOG (fn out =>
                         app (fn s => TextIO.output (out, s)) [
                           " GP: ",
                           Int.toString usedGP, "/", Int.toString totGP,
                           " FP: ",
                           Int.toString usedFP, "/", Int.toString totFP,
                           "\n"
                         ]);
                       (repr, heap))
                    else
                      (repr, heap)
  end

(* fun shrinkSpread (repr, heap, web) = () *)


in (* local *)

structure DecisionOpt :> sig
  val optimize : D.t -> D.t
end = struct
  fun optimize (dec as D.T {repr, allo, heap}) =
    let val (repr, allo, heap) = flattenUnderusedLink (repr, allo, heap)
    in  D.T {repr=repr, allo=allo, heap=heap}
    end
end

end (* local *)

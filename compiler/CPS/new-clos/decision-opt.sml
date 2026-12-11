(* decide-opt.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Perform some simple optimizations for the decided closure representations.
 * Currently, the only optimization is to eliminate shared closures that are
 * only used once. This is also the module where mixed closures are generated.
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
  | slots (D.MixedBlock (ptrs, _, _)) = ptrs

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
      fun isUnderused { entries, links } =
        CPS.FunSet.isEmpty entries andalso ES.numItems links <= small
      fun collect (e, usage, set) =
        if isUnderused usage then ES.add (set, e) else set
  in  EM.foldli collect ES.empty usage
  end

fun replaceEnv (env: D.EnvID.t, content: D.object, object: D.object)
  : D.object =
  let val (ptrs, raws) =
        case content
          of D.Record (slots, _) => (slots, [])
           | D.RawBlock (slots, _) => ([], slots)
           | D.MixedBlock (ptrs, raws, _) => (ptrs, raws)
      fun repl [] = []
        | repl (D.EnvID e :: rest) =
            if D.EnvID.same (e, env) then
              ptrs @ rest
            else
              D.EnvID e :: repl rest
        | repl (s :: rest) = s :: repl rest
      fun merge (slots, suffix, shared) =
        case (repl slots, suffix @ raws)
          of (slots, []) => D.Record (slots, shared)
           | ([], raws) => D.RawBlock (raws, CPS.RK_RAWBLOCK)
           | (slots, raws) => D.MixedBlock (slots, raws, shared)
  in  case object
        of D.RawBlock _ => object
         | D.Record (slots, shared) => merge (slots, [], shared)
         | D.MixedBlock (ptrs, raws, shared) => merge (ptrs, raws, shared)
  end

structure EnvSCC = GraphSCCFn(EM.Key)

fun embedUnderused (heap, usage: parent EM.map, underused: ES.set): D.heap =
  let fun follow (e: D.EnvID.t) =
        ES.toList (#links (EM.lookup (usage, e)))
      fun removeAndEmbed (e, heap) =
        let val (heap, object) = EM.remove (heap, e)
        in  foldl (fn (e', heap) =>
              EM.insert (heap, e',
                replaceEnv (e, object, EM.lookup (heap, e')))
            ) heap (follow e)
        end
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
 * Children are embedded before their parents, so a parent carries the
 * merged fields with it when it is embedded in turn. Scanned fields stay
 * at the replaced pointer's position; raw fields go in the raw suffix.
 *)
fun flattenUnderusedLink (repr, allo, heap) =
  let val usage = getUsage (repr, heap)
      val () = LOG(fn out => sayUsage (out, usage))
      val underused = findUnderused usage
      val () = LOG(fn out => (
        say (out, "underused: "); sayES (out, underused); say (out, "\n")))
      val heap = embedUnderused (heap, usage, underused)
      val allo = removeAllo (allo, underused)
  in  (repr, allo, heap)
  end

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

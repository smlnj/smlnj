(* decide-convention.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Decide a representation convention (see convention.sml) for each closure
 * class.
 *)

local

fun impossible message =
  ClosureUtil.impossible ("decide-convention", message)

(* shorthands *)
structure CF   = ControlFlow
structure LV   = LambdaVar
structure S    = SyntacticInfo
structure W    = Web
structure WC   = WebConvention
structure CGoptions = Control.CG

fun isFloatTy (CPS.FLTt _) = true
  | isFloatTy _ = false

fun isUntaggedIntTy (CPS.NUMt { tag, ... }) = not tag
  | isUntaggedIntTy _ = false

fun varOf (CPS.VAR var) = var
  | varOf _ = raise impossible "not a var"

fun mapL (f: 'a -> 'b) : 'a vector -> 'b list =
  Vector.foldr (fn (x, lst) => f x :: lst) []

datatype 'a cons
  = Min of 'a cons * 'a cons list (* non-empty list *)
  | Var of 'a
  | Num of int

fun consToString var =
  let fun tos (Min (con, cons)) =
            concat ["Min [", String.concatWithMap ", " tos (con::cons), "]"]
        | tos (Var v) = var v
        | tos (Num i) = concat ["Num ", Int.toString i]
  in  tos
  end
val _ = consToString : ('a -> string) -> 'a cons -> string

fun max2 ((i1, j1), (i2, j2)) = (Int.max (i1, i2), Int.max (j1, j2))

fun min2 ((i1, j1), (i2, j2)) = (Int.min (i1, i2), Int.min (j1, j2))

fun evaluate (asgn: 'a -> int) : 'a cons -> int =
  let fun eval (Num i) = i
        | eval (Var x) = (asgn x handle e => raise e)
        | eval (Min (c, cs)) =
            foldl (fn (c, min) => Int.min (eval c, min)) (eval c) cs
  in  eval
  end

fun countregs ([], [], gp, fp) = (gp, fp)
  | countregs (_ :: xs, ty :: tys, gp, fp) =
      if isFloatTy ty then
        countregs (xs, tys, gp, fp + 1)
      else
        countregs (xs, tys, gp + 1, fp)
  | countregs _ = raise ListPair.UnequalLengths

val GPBogT = CPSUtil.BOGt
val FPBogT = CPS.FLTt Target.defaultRealSz

datatype ckind
  = Function of CPS.function
  | Callsite of CPS.label (* label of the APP exp *)

type scons = ckind cons

(****************************************************************************
 * Logging facilities                                                       *
 ****************************************************************************)

val LOG = ClosureUtil.DEBUG
fun say' (out, texts) = app (fn s => TextIO.output (out, s)) texts
fun commasep f lst = String.concatWithMap "," f lst
fun nlsep    f lst = String.concatWithMap "\n" f lst
val _ = commasep : ('a -> string) -> 'a list -> string
val _ = nlsep    : ('a -> string) -> 'a list -> string

fun ckindToString (Function f) = concat ["Func ", LV.lvarName (#2 f)]
  | ckindToString (Callsite label) = concat ["Call ", LV.lvarName label]

val sconsToString = consToString ckindToString
  : scons -> string

type constraint = {gp: scons, fp: scons}

(* from free-analysis.sml *)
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

fun scanCallsite ([], visited, cs, gsz, fsz) = (cs, gsz, fsz)
  | scanCallsite (stage0 :: todo, visited, cs, gsz, fsz) =
      if CF.SSet.member (visited, stage0) then
        scanCallsite (todo, visited, cs, gsz, fsz)
      else
        let val CF.Stage { succs, succlbl, maxLiveGP, maxLiveFP, ... } = stage0
            val visited = CF.SSet.add (visited, stage0)
        in case succs
              of (CF.Return | CF.TailCall _) =>
                   scanCallsite (todo, visited, cs,
                                 Int.max (gsz, maxLiveGP), Int.max (fsz, maxLiveFP))
                   (* NOTE: TailCall doesn't need to be accounted for here because
                    * webConstraint continuation free in those functions. *)
               | CF.Call (_, CF.Cont { stage, ... }) =>
                   scanCallsite (stage :: todo, visited,
                     (succlbl, succs) :: cs,
                     Int.max (gsz, maxLiveGP), (* necessary? *)
                     Int.max (fsz, maxLiveFP)
                   )
               | CF.Raise _ =>
                   scanCallsite (todo, visited, cs, gsz, fsz)
               | CF.Join (CF.Cont { stage, ... }) =>
                   scanCallsite (stage :: todo, visited,
                     cs,
                     Int.max (gsz, maxLiveGP),
                     Int.max (fsz, maxLiveFP)
                   )
               | CF.Branch stages =>
                   let val { likely, unlikely=_ } = partBranch stages
                   in  scanCallsite (likely @ todo, visited,
                         cs,
                         Int.max (gsz, maxLiveGP),
                         Int.max (fsz, maxLiveFP)
                       )
                   end
        end

fun bodyConstraint (
  f as CF.Function { cps, entry, ... }: CF.function,
  syn: S.t,
  web: W.ctx,
  default: constraint,
  maxgpregs: int,
  maxfpregs: int
): constraint =
  let fun build ((kind, name, args, tys, body), entry) =
        let
            (* val () = print ("BEGINNING\n") *)
            (* val () = print (CF.toStringF f ^ "\n") *)
            val (cs, gpLive, fpLive) =
              scanCallsite ([entry], CF.SSet.empty, [], 0, 0)
            (* val () = print "end\n" *)
            (* In case there are some dead arguments *)
            val (gpArgs, fpArgs) = countregs (args, tys, 0, 0)
            val gpLive  = Int.max (gpLive + 4, gpArgs) (* base line 4 minimum *)
            val fpLive  = Int.max (fpLive, fpArgs)
            val stdlink =
              case kind
                of (CPS.ESCAPE | CPS.CONT) => 1
                 | _ => 0
            val gpAvail = Int.max (0, maxgpregs - stdlink - gpLive)
            val fpAvail = Int.max (0, maxfpregs - fpLive)
            val callsiteCons = map (fn (label, _) => Var (Callsite label)) cs
            val gpRegCons = Num gpAvail
            val fpRegCons = Num fpAvail
            (*> DEBUG *)
            val () = LOG(fn out => say' (out, [
              "*** Function ", LV.lvarName name, "\n",
              "  gpLive=", Int.toString gpLive, " fpLive=", Int.toString fpLive, "\n",
              "  gpAvail=", Int.toString gpAvail, " fpAvail=", Int.toString fpAvail, "\n",
              "  callsites:\n",
                nlsep (fn (label, succ) =>
                  concat ["    ",
                    LV.lvarName label, ": ", CF.toStringSucc succ
                  ]
                ) cs,
              "\n"
            ]))
            (*< DEBUG *)
        in  { gp=Min (gpRegCons, callsiteCons), fp=Min (fpRegCons, callsiteCons) }
        end
  in  case W.pollution (W.webOfFun (web, cps))
        of W.Escaped => default
         | (W.Clean | W.Boxed) => build (cps, entry)
  end

fun callsiteConstraint (
  call as (label, f, args): (CPS.label * CPS.value * CPS.value list),
  web: W.ctx,
  default: constraint
) : constraint =
  let val callee = varOf f
      fun nonEmpty [] = raise impossible "web with no definitions"
        | nonEmpty (x :: xs) = (x, xs)
      fun fromDefs fs =
        { gp = Min (nonEmpty (mapL (Var o Function) fs)),
          fp = Min (nonEmpty (mapL (Var o Function) fs)) }
  in  case W.webOfVar (web, callee)
        of NONE => default
         | SOME w =>
             case W.content w
               of { pollution=W.Escaped, ... } => default
                | { defs, ... } => fromDefs defs
  end

(* The register budgets depend on one another: a function body must leave
 * room for the conventions used by its calls, and a call must accommodate
 * its possible callees. We start with the supplied maximum and repeatedly
 * tighten the bounds. The updates must be monotone downward; increasing a
 * bound would invalidate that fixed-point procedure. GP and FP constraints
 * are solved separately.
 *)
fun solveConstraint (
  fcons: scons CPS.FunMap.map,
  ccons: scons LV.Map.map,
  maxregs: int
) : (CPS.function -> int) * ((CPS.label * CPS.value * CPS.value list) -> int) =
  let exception Underconstrained
      val ftbl = CPS.FunTbl.mkTable (CPS.FunMap.numItems fcons, Underconstrained)
      val ctbl = LV.Tbl.mkTable      (LV.Map.numItems ccons, Underconstrained)

      fun initasgn _ = maxregs
      fun asgn (Function f) = (CPS.FunTbl.lookup ftbl f handle e => (
            LOG (fn out =>
              TextIO.output (out,
                "need constraint for " ^ LV.lvarName (#2f) ^ "\n"));
            raise e))
        | asgn (Callsite label) = (LV.Tbl.lookup ctbl label handle e => (
            LOG (fn out =>
              TextIO.output (out,
                "need constraint for cs" ^ LV.lvarName label ^ "\n"));
            raise e))

      val insertF = CPS.FunTbl.insert ftbl
      val insertC = LV.Tbl.insert ctbl

      fun initialize () = (
        CPS.FunMap.appi (fn (f, cons) =>
          insertF (f, evaluate initasgn cons)
        ) fcons;
        LV.Map.appi (fn (label, cons) =>
          insertC (label, evaluate initasgn cons)
        ) ccons
      )

      fun update () =
        let val changed = CPS.FunMap.foldli (fn (f, cons, changed) =>
              let val old = CPS.FunTbl.lookup ftbl f handle e => raise e
                  (* val () = print ("updating " ^ LV.lvarName (#2f) ^ "\n") *)
                  (* val () = print ("  " ^ sconsToString cons ^ "\n") *)
                  val new = evaluate asgn cons
                  (* val () = print ("  " ^ sconsToString cons ^ "\n") *)
                  (*< DEBUG *)
                  val () =
                    if new > old then
                      raise impossible "non monotonicity"
                    else ()
                  val () =
                    if new < 0 then raise impossible "below 0" else ()
                  (*> DEBUG *)
              in  insertF (f, new); changed orelse new <> old
              end
            ) false fcons
            val changed = LV.Map.foldli (fn (label, cons, changed) =>
              let val old = LV.Tbl.lookup ctbl label
                  (* val () = print ("updating " ^ LV.lvarName label ^ "\n") *)
                  (* val () = print ("  " ^ sconsToString cons ^ "\n") *)
                  val new = evaluate asgn cons
                  (* val () = print ("  " ^ sconsToString cons ^ "\n") *)
                  (*< DEBUG *)
                  val () =
                    if new > old then
                      raise impossible "non monotonicity"
                    else ()
                  val () =
                    if new < 0 then raise impossible "below 0" else ()
                  (*> DEBUG *)
              in  insertC (label, new); changed orelse new <> old
              end
            ) changed ccons
        in  changed
        end

      fun fixpt 0 = (initialize (); fixpt 1)
        | fixpt i = if update () then fixpt (i + 1) else i

      val niters = fixpt 0
      val () = LOG (fn out => (
        app (fn s => TextIO.output (out, s)) [
          "constraints finished in ", Int.toString niters, " iterations\n"
        ];
        CPS.FunTbl.appi (fn (f, i) =>
          app (fn s => TextIO.output (out, s))
            [LV.lvarName (#2 f), ": ", Int.toString i, "\n"]
        ) ftbl;
        LV.Tbl.appi (fn (label, i) =>
          app (fn s => TextIO.output (out, s))
            [LV.lvarName label, ": ", Int.toString i, "\n"]
        ) ctbl))
  in  (fn f => asgn (Function f) handle e => raise e,
       fn (label, _, _) => asgn (Callsite label) handle e => raise e)
  end

fun webConstraint (
  syn: S.t,
  web: W.ctx,
  minimum: int,
  default: int,
  soln: (CPS.label * CPS.value * CPS.value list) -> int
): W.t -> int =
  let fun isCNTt (CPS.CNTt _) = true
        | isCNTt _ = false
      fun findCnt (f, args, tys) =
        case (args, tys)
          of (CPS.VAR k :: _, SOME (CPS.CNTt _) :: _) => SOME k
           | _ =>
               case S.knownFun syn f
                 of SOME f =>
                      let val fv = S.fv syn f
                          val kfv =
                            LV.Set.filter (fn v => isCNTt (S.typeof syn v)) fv
                      in  case LV.Set.toList kfv
                            of [] => NONE
                             | ks => SOME (List.last ks)
                      end
                  | _ => raise impossible "unknown function without CNT"
      val insert = W.Map.insertWith Int.min
      fun typeof (CPS.VAR v) = SOME (S.typeof syn v)
        | typeof _ = NONE
      fun scanApp (app as (label, f, args), m) =
        let val f = varOf f
        in  case S.typeof syn f
              of CPS.FUNt =>
                   (case findCnt (f, args, map typeof args)
                      of SOME k =>
                           (case W.webOfVar (web, k)
                              of SOME w =>
                                   insert (m, w, Int.max (minimum, soln app))
                               | NONE => m)
                       | NONE => m)
               | _ => m
        end
      val map = S.foldApp syn scanApp W.Map.empty
      val map = W.Map.insert (map, W.stdcont web, default) (* override *)
      val () = LOG(fn out =>
        W.Map.appi (fn (w, i) =>
          say' (out, [W.toString w, "Constraint=", Int.toString i, "\n\n"])
        ) map
      )
  in  fn w => W.Map.lookup (map, w)
        handle NotFound => raise impossible (W.toString w ^ " no constraint")
  end

(* datatype demand = Fin of int | Inf *)
(* fun toString (Fin i) = Int.toString i *)
(*   | toString Inf = "inf" *)
(* fun min (Fin i, Fin j) = Fin (Int.min (i, j)) *)
(*   | min (x as Fin _, Inf) = x *)
(*   | min (Inf, x as Fin _) = x *)
(*   | min (Inf, Inf) = Inf *)
(* fun max (Fin i, Fin j) = Fin (Int.max (i, j)) *)
(*   | max (_, Inf) = Inf *)
(*   | max (Inf, _) = Inf *)
(*   | max (Inf, Inf) = Inf *)

structure WebSCC = GraphSCCFn(Web.Map.Key)

(* A spreading budget alone does not say how many slots a closure needs. We
 * estimate that demand from its free variables, including the
 * representations of captured closures. Captured webs therefore induce
 * dependencies between sizes.
 *
 * We process the SCCs of those dependencies so that recursive captures can
 * be handled together. Restrictions express how much room a capturing
 * closure can provide to the closures inside it; sizes express how much of
 * that room is actually required. Keeping these two quantities separate
 * avoids treating all available registers as mandatory closure contents.
 *)
fun webDemand (
  syn: S.t,
  web: W.ctx,
  minimumGP: int,
  minimumFP: int,
  defaultGP: int,
  defaultFP: int,
  gpconstr: W.t -> int,
  fpconstr: W.t -> int
): {gp: W.t -> int, fp: W.t -> int} =
  let type item = {f: CPS.function, gp: LV.Set.set, webs: W.Set.set, fp: LV.Set.set}
      val emptyM = W.Map.empty
      fun getFV f : item =
        let val fv = S.fv syn f
            val (fp, gp) = LV.Set.partition (isFloatTy o S.typeof syn) fv
            fun addVar (x, ws) =
              case W.webOfVar (web, x)
                of SOME w => if W.kind w = W.Cont then W.Set.add (ws, w) else ws
                 | NONE => ws
            val ws = LV.Set.foldl addVar W.Set.empty gp
        in  {f=f, gp=gp, webs=ws, fp=fp}
        end
      val fvmap: item list W.Map.map = W.fold (fn (_, w, m) =>
        case W.content w
          of { kind=W.Cont, defs, ... } =>
               W.Map.insert (m, w, mapL getFV defs)
           | _ => m
      ) emptyM web
      fun follow w =
        let val webs = foldl (fn ({webs=ws, ...}, webs) =>
              W.Set.union (
                webs,
                W.Set.filter (fn w => W.Map.inDomain (fvmap, w)) ws
              )
            ) W.Set.empty (W.Map.lookup (fvmap, w))
        in  W.Set.toList webs
        end
      val components =
        WebSCC.topOrder' { roots=W.Map.listKeys fvmap, follow=follow }

      fun calcRestr (gpmax, fpmax) ({f, gp, fp, webs}: item, (gprestr, fprestr))=
        let (* How many do I need? *)
            val gpnum = LV.Set.numItems gp
            val fpnum = LV.Set.numItems fp
            (* How many can I provide? *)
            val gpextra = Int.max (1, gpmax - gpnum)
            val fpextra = Int.max (0, fpmax - fpnum)
            (* Inform the captured webs their new restriction *)
            val insert = W.Map.insertWith Int.min
            val (gprestr, fprestr) = W.Set.foldl (fn (w, (gp, fp)) =>
                (insert (gp, w, gpextra), insert (fp, w, fpextra))
              ) (gprestr, fprestr) webs
        in  (gprestr, fprestr)
        end

      fun resolveSize (gpsizes, fpsizes) ({f, gp, fp, webs}: item) =
        let val (gpextra, fpextra) = W.Set.foldl (fn (w, (gp, fp)) =>
              let val gp' = W.Map.lookup (gpsizes, w)
                  val fp' = W.Map.lookup (fpsizes, w)
              in  (gp + gp', fp + fp')
              end
            ) (0, 0) webs
        in  (LV.Set.numItems gp + gpextra, LV.Set.numItems fp + fpextra)
        end

      fun propagateRestr' (w, (gprestr, fprestr)) =
        let val items = W.Map.lookup (fvmap, w)
            val gpc = gpconstr w and fpc = fpconstr w
            val gpr = Option.getOpt (W.Map.find (gprestr, w), gpc)
            and fpr = Option.getOpt (W.Map.find (fprestr, w), fpc)
            val gpmax = Int.min (gpc, gpr) and fpmax = Int.min (fpc, fpr)
            val (gpmax, fpmax) =
              if W.pollution w = W.Escaped then
                (defaultGP, defaultFP)
              else
                (gpmax, fpmax)
        in  foldl (calcRestr (gpmax, fpmax)) (gprestr, fprestr) items
        end

      fun propagateRestr (WebSCC.SIMPLE w, acc) =
            propagateRestr' (w, acc)
        | propagateRestr (WebSCC.RECURSIVE ws, acc) =
            foldl propagateRestr' acc ws

      fun propagateSize (gprestr, fprestr)
                        (WebSCC.SIMPLE w, (gpsizes, fpsizes)) =
            let val items = W.Map.lookup (fvmap, w)
                val gpc = gpconstr w and fpc = fpconstr w
                val gpr = Option.getOpt (W.Map.find (gprestr, w), gpc)
                and fpr = Option.getOpt (W.Map.find (fprestr, w), fpc)
                val gpmax = Int.min (gpc, gpr) and fpmax = Int.min (fpc, fpr)
                val (gp, fp) =
                  if W.pollution w = W.Escaped then
                    (defaultGP, defaultFP)
                  else
                    let val (gp, fp) = foldl (fn (w, acc) =>
                            max2 (resolveSize (gpsizes, fpsizes) w, acc)
                          ) (minimumGP, minimumFP) items
                    (* A web needs enough slots for its largest definition,
                     * subject to the tightest caller/capture budget. Values
                     * beyond that budget will have to be represented
                     * through heap storage.
                     *)
                    in  (Int.min (gpmax, gp), Int.min (fpmax, fp))
                    end
                (* The estimated demand may be smaller than the minimum
                 * interface supported by the convention. Keep that minimum
                 * even for a definition with few captured values.
                 *)
                val gp = Int.max (gp, minimumGP)
                and fp = Int.max (fp, minimumFP)
            in  (W.Map.insert (gpsizes, w, gp), W.Map.insert (fpsizes, w, fp))
            end
        | propagateSize (gprestr, fprestr)
                        (WebSCC.RECURSIVE ws, (gpsizes, fpsizes)) =
            let fun rmwebs {f, gp, fp, webs} =
                  {f=f, gp=gp, fp=fp, webs=W.Set.subtractList (webs, ws)}
                fun use'em'all (w, (gpsizes, fpsizes)) =
                  let val items = W.Map.lookup (fvmap, w)
                      val gpc = gpconstr w and fpc = fpconstr w
                      val gpr = Option.getOpt (W.Map.find (gprestr, w), gpc)
                      and fpr = Option.getOpt (W.Map.find (fprestr, w), fpc)
                      val gpmax = Int.min (gpc, gpr)
                      and fpmax = Int.min (fpc, fpr)
                      val (gp, fp) =
                        if W.pollution w = W.Escaped then
                          (defaultGP, defaultFP)
                        else
                          let val (gp, fp) = foldl (fn (w, acc) =>
                                  max2 (resolveSize (gpsizes, fpsizes) (rmwebs w), acc)
                                ) (minimumGP, minimumFP) items
                          in  (Int.min (gpmax, gp), Int.min (fpmax, fp))
                          end
                      val gp = Int.max (gp, minimumGP)
                      and fp = Int.max (fp, minimumFP)
                  in  (W.Map.insert (gpsizes, w, gp),
                       W.Map.insert (fpsizes, w, fp))
                  end
            in  foldl use'em'all (gpsizes, fpsizes) ws
            end

      val (gprestr, fprestr) =
        foldl propagateRestr (emptyM, emptyM) components

      val (gpsizes, fpsizes) =
        foldr (propagateSize (gprestr, fprestr)) (emptyM, emptyM) components

      val () = LOG (fn out => (
        W.Map.appi (fn (w, i) =>
          app (fn s => TextIO.output (out, s))
            [W.toString w, "GP Restriction=", Int.toString i, "\n\n"]
        ) gprestr;
        W.Map.appi (fn (w, i) =>
          app (fn s => TextIO.output (out, s))
            [W.toString w, "FP Restriction=", Int.toString i, "\n\n"]
        ) fprestr
      ))

      val () = LOG (fn out => (
        W.Map.appi (fn (w, i) =>
          app (fn s => TextIO.output (out, s))
            [W.toString w, "GP Size=", Int.toString i, "\n\n"]
        ) gpsizes;
        W.Map.appi (fn (w, i) =>
          app (fn s => TextIO.output (out, s))
            [W.toString w, "FP Size=", Int.toString i, "\n\n"]
        ) fpsizes
      ))

  in  {gp=fn w => W.Map.lookup (gpsizes, w),
       fp=fn w => W.Map.lookup (fpsizes, w)}
  end

in (* local *)

(**** Main ****)

functor DecideConventionFn(MachSpec: MACH_SPEC) :> sig
  type t = Web.t -> WebConvention.t

  val null : t
  val sco : t
  val decide : S.t * Web.ctx * CF.graph list -> t
end = struct

  val maxgpregs = MachSpec.numArgRegs + MachSpec.numCalleeSaves + 1 (* stdarg *)
  val maxfpregs = MachSpec.numFloatArgRegs - 2 (* save 2 as temps *)
  val numCSgpregs = MachSpec.numCalleeSaves
  val numCSfpregs = MachSpec.numFloatCalleeSaves
  val unboxedfloat = MachSpec.unboxedFloats
  val spillAreaSz = MachSpec.spillAreaSz

  val minCSgpregs = numCSgpregs
  val minCSfpregs = 0

  val stdfun : WC.t = WC.stdfun
  val stdcnt : WC.t = WC.stdcnt numCSgpregs

  type t = Web.t -> WebConvention.t

  fun null (web: W.t) =
    case W.content web
      of {defs=(#[_]), uses=(#[_]), pollution=W.Clean, ...} => WC.FirstOrder
       | {kind=W.User, ... } => stdfun
       | {kind=W.Cont, ... } => stdcnt

  fun sco (web: W.t) =
    case W.content web
      of {defs=(#[_]), uses=(#[_]), pollution=W.Clean, ...} => WC.FirstOrder
       | {defs=(#[_]), pollution=(W.Boxed|W.Clean), kind=W.User, ...} =>
           WC.Boxed { needscode=false }
       | {defs=(#[_]), pollution=(W.Boxed|W.Clean), kind=W.Cont, ...} =>
           WC.Spread {
             needscode=false,
             slots=List.tabulate (numCSgpregs, fn _ => GPBogT)
           }
       | {kind=W.User, ... } => stdfun
       | {kind=W.Cont, ... } => stdcnt

  fun mkfmap (graphs: CF.graph list): CF.function CPS.FunMap.map =
    let fun union x = CPS.FunMap.unionWith #1 x
    in  foldl (fn (CF.Graph { fmap, ... }, fm) => union (fmap, fm))
              CPS.FunMap.empty graphs
    end

  fun decide (syn: S.t, web: W.ctx, graphs: CF.graph list) : t =
    let val default = { gp=Num (numCSgpregs + 1), fp=Num numCSfpregs }
        val fmap = mkfmap graphs
        val (fGPCons, fFPCons) = S.foldF syn (fn (f, (fGPCons, fFPCons)) =>
          case #1 f
            of (CPS.CONT|CPS.KNOWN_CONT) => (fGPCons, fFPCons)
             | _ =>
                let val func = CPS.FunMap.lookup (fmap, f)
                    val { gp, fp } =
                      bodyConstraint (func, syn, web, default, maxgpregs, maxfpregs)
                in  (CPS.FunMap.insert (fGPCons, f, gp),
                     CPS.FunMap.insert (fFPCons, f, fp))
                end
        ) (CPS.FunMap.empty, CPS.FunMap.empty)
        val (cGPCons, cFPCons) =
          S.foldApp syn (fn (call as (label, f, _), (cGPCons, cFPCons)) =>
            case S.typeof syn (varOf f)
              of CPS.CNTt _ => (cGPCons, cFPCons)
               | _ =>
                  let val { gp, fp } = callsiteConstraint (call, web, default)
                  in  (LV.Map.insert (cGPCons, label, gp),
                       LV.Map.insert (cFPCons, label, fp))
                  end
          ) (LV.Map.empty, LV.Map.empty)

        val (fGPSoln, cGPSoln) = solveConstraint (fGPCons, cGPCons, maxgpregs)
        val (fFPSoln, cFPSoln) = solveConstraint (fFPCons, cFPCons, maxfpregs)
        val wGPSoln = webConstraint (syn, web, minCSgpregs, numCSgpregs, cGPSoln)
        val wFPSoln = webConstraint (syn, web, minCSfpregs, numCSfpregs, cFPSoln)
        val {gp=gpassn, fp=fpassn} =
          webDemand (syn, web, minCSgpregs, minCSfpregs, numCSgpregs, numCSfpregs, wGPSoln, wFPSoln)
    in  fn w =>
        case W.content w
          of {defs=(#[_]), uses=(#[_]), pollution=W.Clean, ...} => WC.FirstOrder
           | {defs=(#[_]), pollution=(W.Boxed|W.Clean), kind=W.User, ...} =>
               WC.Boxed { needscode=false }
           | {defs=(#[_]), pollution=(W.Boxed|W.Clean), kind=W.Cont, ...} =>
               WC.Spread {
                 needscode=false,
                 slots=List.tabulate (gpassn w, fn _ => GPBogT) @
                       List.tabulate (fpassn w, fn _ => FPBogT)
               }
           | {defs=_, pollution=(W.Boxed|W.Clean), kind=W.Cont, ...} =>
               WC.Spread {
                 needscode=true,
                 slots=List.tabulate (gpassn w, fn _ => GPBogT) @
                       List.tabulate (fpassn w, fn _ => FPBogT)
               }
           | {kind=W.User, ... } => stdfun
           | {kind=W.Cont, ... } => stdcnt
    end
end

end (* local *)

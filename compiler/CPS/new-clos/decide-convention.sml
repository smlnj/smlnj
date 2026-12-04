(* decide-convention.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Decide a representation convention (see convention.sml) for each closure
 * class.
 *)

local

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
  | varOf _ = raise Fail "not a var"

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

fun LOG f = if !CGoptions.comment then (f (); ()) else ()
val say = Control.Print.say
val say' = app say
fun commasep f lst = String.concatWithMap "," f lst
fun nlsep    f lst = String.concatWithMap "\n" f lst
val _ = commasep : ('a -> string) -> 'a list -> string
val _ = nlsep    : ('a -> string) -> 'a list -> string

fun ckindToString (Function f) = concat ["Func ", LV.lvarName (#2 f)]
  | ckindToString (Callsite label) = concat ["Call ", LV.lvarName label]

val sconsToString = consToString ckindToString
  : scons -> string

type constraint = {gp: scons, fp: scons}

fun bodyConstraint (
  f: CPS.function,
  syn: S.t,
  web: W.ctx,
  default: constraint,
  maxgpregs: int,
  maxfpregs: int
): constraint =
  let fun addFV (v, {gp, fp}) =
        if isFloatTy (S.typeof syn v) then
          {gp=gp, fp=LV.Set.add (fp, v)}
        else
          {gp=LV.Set.add (gp, v), fp=fp}
      fun rmvFV (v, {gp, fp}) =
        if isFloatTy (S.typeof syn v) then
          {gp=gp, fp=LV.Set.subtract (fp, v)}
        else
          {gp=LV.Set.subtract (gp, v), fp=fp}
      fun rmvFVs (vs, fv) = foldl rmvFV fv vs
      fun mrgFV ({gp=gpFV1, fp=fpFV1}, {gp=gpFV2, fp=fpFV2}) =
        {gp=LV.Set.union (gpFV1, fpFV2), fp=LV.Set.union (fpFV1, fpFV2)}
      fun addVal (CPS.VAR v, fv) = addFV (v, fv)
        | addVal (_, fv) = fv
      fun addVals (values, fv) = foldl addVal fv values
      val empty = {gp=LV.Set.empty, fp=LV.Set.empty}
      val sz0   = {gp=0, fp=0}
      fun addField ((value, _), fv) = addVal (value, fv)
      fun getFV f =
        let val fv = S.groupFV syn (S.groupOf syn f)
            val (fp, gp) = LV.Set.partition (isFloatTy o (S.typeof syn)) fv
        in  {fp=fp, gp=gp}
        end
      (* val {fp=fpFV0, gp=gpFV0} = getFV f *)
      (* Consider sharing more here *)
      fun updSz ({gp=gpFV, fp=fpFV}, {gp=gpSz, fp=fpSz}) =
        (* { gp=Int.max (gpSz, LV.Set.numItems (LV.Set.difference (gpFV, gpFV0))), *)
        (*   fp=Int.max (fpSz, LV.Set.numItems (LV.Set.difference (fpFV, fpFV0))) } *)
        { gp=Int.max (gpSz, LV.Set.numItems gpFV),
          fp=Int.max (fpSz, LV.Set.numItems fpFV) }
      fun mrgSz ({gp=gpSz1, fp=fpSz1}, {gp=gpSz2, fp=fpSz2}) =
        { gp=Int.max (gpSz1, gpSz2), fp=Int.max(fpSz1, fpSz2) }
      datatype cexp = datatype CPS.cexp
      fun scan (APP (app as (_, f, args))) =
            let val f  = varOf f
                val fv = addVals (CPS.VAR f :: args, empty)
                val cs = case S.typeof syn f of CPS.CNTt _ => [] | _ => [app]
            in  {fv=fv, sz=updSz (fv, {gp=0, fp=0}), cs=cs}
            end
        | scan (FIX (functions, e)) =
            foldl (
              fn (((CPS.CONT | CPS.KNOWN_CONT), _, args, _, body),
                  {fv=fv0, sz=sz0, cs=cs0}) =>
                   let val {fv, sz, cs} = scan body
                       val fv = mrgFV (rmvFVs (args, fv), fv0)
                       val sz = mrgSz (updSz (fv, sz), sz0)
                       val cs = cs @ cs0
                   in  {fv=fv, sz=sz, cs=cs}
                   end
               | (f, {fv=fv0, sz=sz0, cs=cs0}) =>
                   let val fv = rmvFV (#2 f, getFV f)
                       val fv = mrgFV (fv, fv0)
                       val sz = mrgSz (updSz (fv, {gp=0, fp=0}), sz0)
                   in  {fv=fv, sz=sz, cs=cs0}
                   end
            ) (scan e) functions
        | scan (BRANCH (_, args, _, e1, e2)) =
            let val {fv=fv1, sz=sz1, cs=cs1} = scan e1
                val {fv=fv2, sz=sz2, cs=cs2} = scan e2
                val fv = addVals (args, mrgFV (fv1, fv2))
                val sz = updSz (fv, mrgSz (sz1, sz2))
                val cs = cs1 @ cs2
            in  {fv=fv, sz=sz, cs=cs}
            end
        | scan (SWITCH (v, _, exps)) =
            let val {fv, sz, cs} = foldl (fn (e, {fv=fv0, sz=sz0, cs=cs0}) =>
                  let val {fv, sz, cs} = scan e
                      val fv = mrgFV (fv, fv0)
                      val sz = updSz (fv, mrgSz (sz, sz0))
                      val cs = cs @ cs0
                  in  {fv=fv, sz=sz, cs=cs}
                  end
                ) {fv=empty, sz={gp=0, fp=0}, cs=[]} exps
                val fv = addVal (v, fv)
                val sz = updSz (fv, sz)
            in  {fv=fv, sz=sz, cs=cs}
            end
        | scan (RECORD (_, fields, v, e)) =
            let val {fv, sz, cs} = scan e
                val fv = foldl addField fv fields
                val sz = updSz (fv, sz)
            in  {fv=fv, sz=sz, cs=cs}
            end
        | scan (SELECT (_, v, x, _, e)) =
            let val {fv, sz, cs} = scan e
                val fv = rmvFV (x, addVal (v, fv))
                val sz = updSz (fv, sz)
            in  {fv=fv, sz=sz, cs=cs}
            end
        | scan (OFFSET _) = raise Fail "offset"
        | scan (SETTER (_, args, _, e)) =
            let val {fv, sz, cs} = scan e
                val fv = addVals (args, fv)
                val sz = updSz (fv, sz)
            in  {fv=fv, sz=sz, cs=cs}
            end
        | scan (LOOKER (_, args, x, _, e)
               |ARITH  (_, args, x, _, e)
               |PURE   (_, args, x, _, e)) =
            let val {fv, sz, cs} = scan e
                val fv = rmvFV (x, addVals (args, fv))
                val sz = updSz (fv, sz)
            in  {fv=fv, sz=sz, cs=cs}
            end
        | scan (RCC (_, _, _, args, rets, e)) =
            let val {fv, sz, cs} = scan e
                val fv = rmvFVs (map #1 rets, addVals (args, fv))
                val sz = updSz (fv, sz)
            in  {fv=fv, sz=sz, cs=cs}
            end
      fun build (kind, name, args, tys, body) =
        let val {sz={gp=gpLive, fp=fpLive}, cs, ...} = scan body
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
            val callsiteCons = map (fn (label, _, _) => Var (Callsite label)) cs
            val gpRegCons = Num gpAvail
            val fpRegCons = Num fpAvail
            (*> DEBUG *)
            val () = LOG(fn()=> say' [
              "*** Function ", LV.lvarName name, "\n",
              "  gpLive=", Int.toString gpLive, " fpLive=", Int.toString fpLive, "\n",
              "  gpAvail=", Int.toString gpAvail, " fpAvail=", Int.toString fpAvail, "\n",
              "  callsites:\n",
                nlsep (fn (label, f, args) =>
                  concat ["    ",
                    LV.lvarName label, ": ", PPCps.value2str f,
                    "(", commasep PPCps.value2str args, ")"
                  ]
                ) cs,
              "\n"
            ])
            (*< DEBUG *)
        in  { gp=Min (gpRegCons, callsiteCons), fp=Min (fpRegCons, callsiteCons) }
        end
  in  case W.pollution (W.webOfFun (web, f))
        of W.Escaped => default
         | (W.Clean | W.Boxed) => build f
  end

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
            val () = LOG(fn()=> say' [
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
            ])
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
      fun nonEmpty [] = raise Fail "web with no definitions"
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
            print ("need constraint for " ^ LV.lvarName (#2f) ^ "\n"); raise e))
        | asgn (Callsite label) = (LV.Tbl.lookup ctbl label handle e => (
            print ("need constraint for cs" ^ LV.lvarName label ^ "\n"); raise e))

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
                    if new > old then raise Fail "non monotonicity" else ()
                  val () =
                    if new < 0 then raise Fail "below 0" else ()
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
                    if new > old then raise Fail "non monotonicity" else ()
                  val () =
                    if new < 0 then raise Fail "below 0" else ()
                  (*> DEBUG *)
              in  insertC (label, new); changed orelse new <> old
              end
            ) changed ccons
        in  changed
        end

      fun fixpt 0 = (initialize (); fixpt 1)
        | fixpt i = if update () then fixpt (i + 1) else i

      val niters = fixpt 0
      (*>DEBUG *)
      (* val () = app print ["constraints finished in ", Int.toString niters, " iterations\n"] *)
      (* val () = ( *)
      (*   CPS.FunTbl.appi (fn (f, i) => *)
      (*     app print [LV.lvarName (#2 f), ": ", Int.toString i, "\n"] *)
      (*   ) ftbl; *)
      (*   LV.Tbl.appi (fn (label, i) => *)
      (*     app print [LV.lvarName label, ": ", Int.toString i, "\n"] *)
      (*   ) ctbl *)
      (* ) *)
      (*<DEBUG *)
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
                  | _ => raise Fail "unknown function without CNT"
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
      val () = LOG(fn()=>
        W.Map.appi (fn (w, i) =>
          say' [W.toString w, "Constraint=", Int.toString i, "\n\n"]
        ) map
      )
  in  fn w => W.Map.lookup (map, w) handle NotFound => raise Fail (W.toString w
      ^ " no constraint")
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
                    in  (Int.min (gpmax, gp), Int.min (fpmax, fp))
                    end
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

      val () = LOG (fn()=>(
        W.Map.appi (fn (w, i) =>
          app print [W.toString w, "GP Restriction=", Int.toString i, "\n\n"]
        ) gprestr;
        W.Map.appi (fn (w, i) =>
          app print [W.toString w, "FP Restriction=", Int.toString i, "\n\n"]
        ) fprestr
      ))

      val () = LOG (fn()=>(
        W.Map.appi (fn (w, i) =>
          app print [W.toString w, "GP Size=", Int.toString i, "\n\n"]
        ) gpsizes;
        W.Map.appi (fn (w, i) =>
          app print [W.toString w, "FP Size=", Int.toString i, "\n\n"]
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

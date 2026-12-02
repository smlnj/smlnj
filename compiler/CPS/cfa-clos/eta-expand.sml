(* eta-expand.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Expand continuation if an escaping function calls a known function.
 *   CONSIDER: restrict it to known-tail or known-rec?
 *)

local

structure LV   = LambdaVar
structure LM   = LV.Map
structure LCPS = LabelledCPS
structure D    = ClosureDecision
structure S    = SyntacticInfo
structure SM   = D.SlotMap
structure SS   = D.SlotSet
structure EM   = D.EnvID.Map
structure ES   = D.EnvID.Set
structure W    = Web
structure WC   = WebConvention

structure Kind :> sig
  val fixkind : CPS.function -> CPS.fun_kind LV.Tbl.hash_table
end = struct
  open CPS
  structure Set = struct
    fun new() = ref LV.Set.empty
    fun add set i = set := LV.Set.add(!set, i)
    fun mem set i =  LV.Set.member(!set, i)
    fun rmv set i = set := LV.Set.delete(!set, i)
  end
  structure SCC = GraphSCCFn(struct
    type ord_key = LV.lvar
          val compare = LV.compare
  end)

  fun fixkind cps =
    let
      val kindtbl = LV.Tbl.mkTable (32, Fail "kindtbl")
      val kindM = LV.Tbl.insert kindtbl

      val escapes = Set.new()
      val escapesP = Set.mem escapes
      fun escapesM(VAR v) = Set.add escapes v
        | escapesM _ = ()

      val users = Set.new()
      val usersP = Set.mem users
      val usersM = Set.add users

      val known = Set.new()
      val knownP = Set.mem known
      val knownM = Set.add known
      fun knownK k = (k <> CONT) andalso (k <> ESCAPE)
      fun frmszK k = (k = CONT) orelse (k = KNOWN_TAIL)

      val contset = Set.new()
      val contP = Set.mem contset
      val contM = Set.add contset
      fun contK k = (k = CONT) orelse (k = KNOWN_CONT) (* continuation funs ? *)
      fun econtK k = (k = CONT)                (* escaping continuation funs ? *)

      fun fixkind(fe as (fk as (CONT|KNOWN_CONT),f,vl,cl,ce)) =
             if escapesP f then (contM f; kindM (f, fk))
             else (knownM f; contM f; kindM (f, KNOWN_CONT))
        | fixkind(fe as (fk,f,vl,cl as (CNTt _ :: _),ce)) =
             if escapesP f then (usersM f; kindM (f, ESCAPE))
             else (knownM f; kindM (f, KNOWN_REC))
        | fixkind(fe as (fk,f,vl,cl,ce)) =
             if escapesP f then ()
             else (knownM f; kindM (f, KNOWN_TAIL))

      fun procfix(fk,f,vl,cl,ce) = (fk,f,vl,cl,proc ce)
      and proc(ce) =
            case ce
             of FIX(fl,body) =>
                 let val body' = proc body
                 in  app fixkind (map procfix fl)
                 end
              | APP(v,args) => app escapesM args
              | SWITCH(v,c,l) => app proc l
              | RECORD(rk,l,w,ce) =>
                 (app (escapesM o #1) l)
              | SELECT(i,v,w,t,ce) => proc ce
              | OFFSET(i,v,w,ce) => proc ce
              | LOOKER(p,vl,w,t,ce) =>
                 (app escapesM vl; proc ce)
              | ARITH(p,vl,w,t,ce) =>
                 (app escapesM vl; proc ce)
              | PURE(p,vl,w,t,ce) =>
                 (app escapesM vl; proc ce)
              | SETTER(p,vl,ce) =>
                 (app escapesM vl; proc ce)
              | RCC(k, l, p, vl, wtl, ce) =>
                  (app escapesM vl; proc ce)
              | BRANCH(p,vl,c,e1,e2) =>
                 (app escapesM vl; proc e1; proc e2)
        val _ = procfix cps
    in  kindtbl
    end
end

structure Expand :> sig
  val expand : CPS.function -> CPS.function
end = struct
  open CPS
  fun scan (cps: function) =
    let val cnttbl : fun_kind list LV.Tbl.hash_table =
          LV.Tbl.mkTable (32, Fail "cnttbl")
        val fktbl : fun_kind LV.Tbl.hash_table = Kind.fixkind cps
        fun initCnt k = LV.Tbl.insert cnttbl (k, [])
        fun addCall fk (VAR k) =
              (case LV.Tbl.find cnttbl k
                 of SOME fks => LV.Tbl.insert cnttbl (k, fk::fks)
                  | NONE => ())
          | addCall fk _ = ()
        fun scF (fk, f, args, tys, body) =
              ((case fk of (CONT | KNOWN_CONT) => initCnt f
                         | _ => ());
               (case (args, tys) of (k::_, CNTt _::_) => initCnt k
                                  | _ => ());
               sc body)
        and scC (f, xs) =
          case LV.Tbl.find fktbl f
            of SOME fk => app (addCall fk) xs
             | NONE => app (addCall ESCAPE) xs
        and sc exp =
          case exp
            of FIX(fs, e) => (app scF fs; sc e)
             | APP (VAR f, vl) => scC (f, vl)
             | APP _ => ()
             | (RECORD (_, _, _, e)
               |SELECT (_,_,_,_,e)
               |OFFSET (_,_,_,e)
               |LOOKER (_,_,_,_,e)
               |ARITH  (_,_,_,_,e)
               |PURE   (_,_,_,_,e)
               |SETTER (_,_,e)
               |RCC    (_,_,_,_,_,e)) => sc e
             | SWITCH (_,_,el) => app sc el
             | BRANCH (_,_,_,e1,e2) => (sc e1; sc e2)
        fun dumpcnt (k, fks) =
          app print [
            LV.lvarName k, "->[", String.concatWithMap ","
              (fn CPS.CONT => "std_cont"
                | CPS.KNOWN => "known"
                | CPS.KNOWN_REC => "known_rec"
                | CPS.KNOWN_CHECK => "known_chk"
                | CPS.KNOWN_TAIL => "known_tail"
                | CPS.KNOWN_CONT => "known_cont"
                | CPS.ESCAPE => "std"
                | CPS.NO_INLINE_INTO => "noinline") fks, "]\n"]
    in  scF cps; (* LV.Tbl.appi dumpcnt cnttbl; *)cnttbl
    end

  (*
   * fun f (k, *args) =
   *   let fun k' xs = k xs
   *   in  g (k', *args)
   *   end
   *
   * if f is an escaping function and g is a known function?
   *
   * fun f (k, cs1, cs2, cs3, *args) =
   *   let fun k' (cs1, env, cs3, xs) = #1 env (cs1, #2 env, cs3, xs)
   *       val env = (k, cs2)
   *   in  g (k', cs1, env, cs3, *args)
   *   end
   *)
  fun expand (cps as (fk, f, args, tys, body): function) =
    let
        (* val aliasTbl = LV.Tbl.mkTable (32, Fail "eta-expand: alias") *)
        val dup = LV.dupLvar
        fun mk _ = LV.mkLvar ()
        fun makeHO (x, x', env) = LV.Map.insert (env, x, x')
        fun replaceHO env (CPS.VAR x) =
              (case LV.Map.find (env, x)
                 of SOME x' => CPS.VAR x'
                  | NONE    => CPS.VAR x)
          | replaceHO env value = value
        val usetbl = scan cps
        fun worthEta KNOWN_REC = true
          | worthEta KNOWN_TAIL = false
          | worthEta KNOWN = true
          | worthEta ESCAPE = false
          | worthEta _ = false
        fun shouldEta k =
          case LV.Tbl.find usetbl k
            of SOME [] => false
             | SOME fks => List.all worthEta fks
             | NONE => raise Fail ("no data for " ^ LV.lvarName k)
        fun reduceF (env, fs, e) =
          let fun makeFrag ((CPS.ESCAPE, f, k::xs, (cnt as CPS.CNTt cnttys)::tys, body) :: tl) =
                    if shouldEta k then
                      let
                          (* val () = app print ["eta ", LV.lvarName k, "\n"] *)
                          val k' = dup k
                          val kargs = map mk cnttys
                          val etacont =
                            (CPS.CONT, k', kargs, cnttys,
                               APP (CPS.VAR k, map CPS.VAR kargs))
                          val env = makeHO (k, k', LV.Map.empty)
                          val body = FIX ([etacont], reduce env body)
                          (* val () = print ("trigger " ^ LV.lvarName k' ^ "\n") *)
                      in  (CPS.ESCAPE, f, k::xs, cnt::tys, body) :: makeFrag tl
                      end
                    else
                      (CPS.ESCAPE, f, k::xs, cnt::tys, reduce LV.Map.empty body) :: makeFrag tl
                | makeFrag ((fkind, f, xs, tys, body) :: tl) =
                    (fkind, f, xs, tys, reduce LV.Map.empty body) :: makeFrag tl
                | makeFrag [] = []
          in  FIX (makeFrag fs, reduce env e)
          end
        and reduce env exp =
          (case exp
             of FIX(fs, e) => reduceF (env, fs, e)
              | RECORD (k, vl, w, e) =>
                  RECORD (k, map (fn (v, p) => (replaceHO env v, p)) vl,
                          w, reduce env e)
              | SELECT(i,v,w,t,e) => SELECT(i, replaceHO env v, w, t, reduce env e)
              | OFFSET(i,v,w,e) => OFFSET(i, replaceHO env v, w, reduce env e)
              | SWITCH(v,c,el) => SWITCH(replaceHO env v, c, map (reduce env) el)
              | BRANCH(i,vl,c,e1,e2) =>
                    BRANCH(i, map (replaceHO env) vl, c, reduce env e1, reduce env e2)
              | LOOKER(i,vl,w,t,e) =>
                  LOOKER(i, map (replaceHO env) vl, w, t, reduce env e)
              | ARITH(i,vl,w,t,e) =>
                  ARITH(i, map (replaceHO env) vl, w, t, reduce env e)
              | PURE(i,vl,w,t,e) =>
                  PURE(i, map (replaceHO env) vl, w, t, reduce env e)
              | SETTER(i,vl,e) =>
                  SETTER(i, map (replaceHO env) vl, reduce env e)
              | RCC(k,n,p,vl,wtl,e) =>
                  RCC(k, n, p, map (replaceHO env) vl, wtl, reduce env e)
              | APP(f,vl) => APP (replaceHO env f, map (replaceHO env) vl))
        val cps = (fk, f, args, tys, reduce LV.Map.empty body)
    in  cps
    end
end (* structure Expand *)

structure Contract :> sig
  val contract : LCPS.function * D.t -> LCPS.function
end = struct
  open LCPS

  fun findEtaRedex (
    (fk, f, args, tys, body),
    cmap: CPS.lvar list LV.Map.map,
    D.Closure { code, env },
    heap: D.heap
  ) : (LV.lvar * LV.lvar list * LV.lvar * LV.lvar list) option =
    let val args =
          case code
            of (D.Pointer _ | D.KnownPointer _) => List.drop (args, 1)
             | _ => args
        fun varOf (CPS.VAR v) = v
          | varOf _ = raise Fail "not var"
        val env : D.slot LM.map =
          case env
            of D.Flat slots => ListPair.foldl (fn (arg, slot, map) =>
                 LM.insert (map, arg, slot)
               ) LM.empty (args, slots)
             | _ => raise Fail "impossible"
        val (envargs, argargs) = List.splitAt (args, LM.numItems env)
        val () = app print [
          "envargs: ", String.concatWithMap "," LV.lvarName envargs, "\n",
          "argargs: ", String.concatWithMap "," LV.lvarName argargs, "\n"
        ]
        fun lookup (env, v): LV.lvar option =
          case LM.find (env, v)
            of SOME (D.Expand (v, i, _)) =>
                 (case LV.Map.find (cmap, v)
                    of SOME expands => SOME (List.nth (expands, i))
                     | NONE => NONE)
             | SOME _ => NONE
             | NONE => NONE
        fun select (env, i, w, v): (D.slot LM.map) option =
          case LM.find (env, w)
            of SOME (D.EnvID e) =>
                 (case EM.lookup (heap, e)
                    of D.Record (slots, _) =>
                         SOME (LM.insert (env, v, List.nth (slots, i)))
                     | D.RawBlock _ => NONE)
             | SOME _ => NONE
             | NONE => NONE
        fun matchArgArgs wl =
          ListPair.allEq (fn (CPS.VAR v, w) => LV.same (v, w) | _ => false)
                         (wl, argargs)
        fun matchEnvArgs (envargs', wl, env) =
          let fun scan ([], wl) = matchArgArgs wl
                | scan (_, []) = false
                | scan (v::envargs', CPS.VAR w::wl) =
                   (case lookup (env, w)
                      of NONE => false
                       | SOME w => LV.same (v, w) andalso scan (envargs', wl))
                | scan (v::envargs', _::wl) = false
          in  scan (envargs', wl)
          end
        fun selectApp (SELECT (l, i, CPS.VAR w, v, t, e), env) =
              (case select (env, i, w, v)
                 of NONE => NONE
                  | SOME env => selectApp (e, env))
          | selectApp (APP (l, CPS.VAR g, _::wl), env) =
              (case lookup (env, g)
                 of SOME g' =>
                      (case LM.find (cmap, g')
                         of SOME envargs' =>
                              if matchEnvArgs (envargs', wl, env) then
                                SOME (f, args, g', map varOf wl) (* TODO *)
                              else
                                NONE
                          | NONE => NONE)
                  | NONE => NONE)
          | selectApp _ = NONE
    in  selectApp body
    end

  (* eta-contract can only apply to functions that are not captured by any other
   * functions *)
  (* fun scanEligible (D.T {repr, allo, heap}, cps) = *)
  (*   let fun labels ( *)
  fun contract (cps, D.T {repr, allo, heap}) = raise Fail "unimp"
    (* let val renameTbl = LV.Tbl.mkTable (32, Fail "rename") *)
    (*     fun rename (CPS.VAR v) = *)
    (*           (case LV.Tbl.find renameTbl v *)
    (*              of SOME v' => CPS.VAR v' *)
    (*               | NONE => CPS.VAR v) *)
    (*       | rename value = value *)
    (*     fun addRename (f, g) = LV.Tbl.insert renameTbl (f, g) *)

    (*     val removeSet = ref LV.Set.empty *)
    (*     fun shouldRemove v = LV.Set.member (!removeSet, v) *)
    (*     fun addRemove v = removeSet := LV.Set.add (!removeSet, v) *)

    (*     fun addRedex (f, args, g, args') = *)
    (*       (addRename (f, g); ListPair.appEq addRename (args, args')) *)

    (*     fun reduceF (f as (CPS.CONT, name, args, tys, body)) = *)
    (*           let val *)
    (*     and reduce exp = *)
    (*       (case exp *)
    (*          of FIX(fs, e) => reduceF (env, fs, e) *)
    (*           | RECORD (k, vl, w, e) => *)
    (*               RECORD (k, map (fn (v, p) => (replaceHO env v, p)) vl, *)
    (*                       w, reduce env e) *)
    (*           | SELECT(i,v,w,t,e) => SELECT(i, replaceHO env v, w, t, reduce env e) *)
    (*           | OFFSET(i,v,w,e) => OFFSET(i, replaceHO env v, w, reduce env e) *)
    (*           | SWITCH(v,c,el) => SWITCH(replaceHO env v, c, map (reduce env) el) *)
    (*           | BRANCH(i,vl,c,e1,e2) => *)
    (*                 BRANCH(i, map (replaceHO env) vl, c, reduce env e1, reduce env e2) *)
    (*           | LOOKER(i,vl,w,t,e) => *)
    (*               LOOKER(i, map (replaceHO env) vl, w, t, reduce env e) *)
    (*           | ARITH(i,vl,w,t,e) => *)
    (*               ARITH(i, map (replaceHO env) vl, w, t, reduce env e) *)
    (*           | PURE(i,vl,w,t,e) => *)
    (*               PURE(i, map (replaceHO env) vl, w, t, reduce env e) *)
    (*           | SETTER(i,vl,e) => *)
    (*               SETTER(i, map (replaceHO env) vl, reduce env e) *)
    (*           | RCC(k,n,p,vl,wtl,e) => *)
    (*               RCC(k, n, p, map (replaceHO env) vl, wtl, reduce env e) *)
    (*           | APP(f,vl) => APP (replaceHO env f, map (replaceHO env) vl)) *)
end

structure Contract2 :> sig
  val contract : LCPS.function * (W.t -> WC.t) * W.ctx * D.t
               -> LCPS.function * D.t
end = struct
  open LCPS
  fun isEtaRedex (CPS.CONT, name, args, tys, LCPS.APP (_, CPS.VAR g, args')) =
        if ListPair.allEq (fn (v, CPS.VAR w) => LV.same (v, w) | _ => false) (args, args') then
          SOME g
        else
          NONE
    | isEtaRedex _ = NONE
  fun contract ((fk, name, args, tys, body), webconv, web, dec) =
    let val renameTbl = LV.Tbl.mkTable (32, Fail "rename")
        fun rename (CPS.VAR v) =
              (case LV.Tbl.find renameTbl v
                 of SOME v' => CPS.VAR v'
                  | NONE => CPS.VAR v)
          | rename value = value
        fun addRename (f, g) = LV.Tbl.insert renameTbl (f, g)

        val removeList = ref []
        fun addRemove gr = removeList := gr :: !removeList

        fun webconvV (v: LV.lvar): WC.t =
          case Web.webOfVar (web, v)
            of NONE => WC.stdcnt 3 (* TODO: numCSgpregs *)
             | SOME w => webconv w
        fun webconvF (f: LCPS.function): WC.t = webconv (W.webOfFun (web, f))

        fun sameconv (f: LCPS.function, g: LV.lvar) =
          WC.same (webconvF f, webconvV g)

        fun reduceF _ [] = []
          | reduceF group ((f as (fk, name, args, tys, body)) :: tl) =
              case isEtaRedex f
                of SOME g =>
                     if sameconv (f, g) then
                       (addRename (name, g); addRemove (group, f); tl)
                     else
                       (fk, name, args, tys, reduce body) :: reduceF group tl
                 | NONE => (fk, name, args, tys, reduce body) :: reduceF group tl
        and reduce exp =
          case exp
            of RECORD (l, k, fl, v, e) => RECORD (l, k, fl, v, reduce e)
             | SELECT (l, i, v, w, ty, e) => SELECT (l, i, v, w, ty, reduce e)
             | OFFSET (l, i, v, w, e) => OFFSET (l, i, v, w, reduce e)
             | APP (l, f, args) => APP (l, rename f, map rename args)
             | FIX (l, fs, e) =>
                 (case reduceF (Group.wrap l) fs
                    of [] => reduce e
                     | fs => FIX (l, fs, reduce e))
             | SWITCH (l, v, w, es) => SWITCH (l, v, w, map reduce es)
             | BRANCH (l, p, vs, w, e1, e2) =>
                 BRANCH (l, p, vs, w, reduce e1, reduce e2)
             | SETTER (l, p, xs, e) => SETTER (l, p, xs, reduce e)
             | LOOKER (l, p, xs, v, ty, e) => LOOKER (l, p, xs, v, ty, reduce e)
             | ARITH (l, p, xs, v, ty, e) => ARITH (l, p, xs, v, ty, reduce e)
             | PURE (l, p, xs, v, ty, e) => PURE (l, p, xs, v, ty, reduce e)
             | RCC (l, b, n, p, xs, rs, e) =>
                RCC (l, b, n, p, xs, rs, reduce e)
        val body = reduce body
        (* val dec = foldl (fn ((group, f), D.T {repr, allo, heap}) => *)
        (*   let val (repr, _) = LCPS.FunMap.remove (repr, f) *)
        (*       val (allo, envs) = Group.Map.remove (allo, group) *)
        (*       val heap = *)
        (*         foldl (fn (env, heap) => #1 (EM.remove (heap, env))) heap envs *)
        (*   in  D.T {repr=repr, allo=allo, heap=heap} *)
        (*   end *)
        (* ) dec (!removeList) *)
    in  ((fk, name, args, tys, body), dec)
    end
end

in (* local *)

structure EtaConv :> sig
  val expand : CPS.function -> CPS.function
  val contract : LCPS.function * (W.t -> WC.t) * W.ctx * D.t
               -> LCPS.function * D.t
end = struct
  val expand = Expand.expand
  val contract = Contract2.contract
end

end  (* local *)

(* transform.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Execute the closure decision.
 *)

structure Transform :> sig
  val transform
    : CPS.function * ClosureDecision.t * Web.ctx * SyntacticInfo.t
   -> CPS.function
end = struct
  fun impossible message =
    ClosureUtil.impossible ("transform", message)
  structure D = ClosureDecision
  structure EnvID = D.EnvID
  structure LV = LambdaVar
  structure S = SyntacticInfo
  structure W = Web
  structure G = S.Group
  structure Config = Control.CL

  val bogusTy = CPS.PTRt CPS.VPT
  val bogusFltTy = CPS.FLTt Target.defaultRealSz
  val bogusCNTty = CPS.CNTt []
  (* val defunTy = CPS.NUMt { sz=Target.defaultIntSz, tag=true } *)

  fun isFloatTy (CPS.FLTt _) = true
    | isFloatTy _ = false

  fun isUntaggedIntTy (CPS.NUMt { tag, ... }) = not tag
    | isUntaggedIntTy _ = false

  fun isMLTy ty = not (isFloatTy ty) andalso not (isUntaggedIntTy ty)

  fun eraseTy ty = if isMLTy ty then bogusTy else ty

  val varOfEnv = EnvID.unwrap : EnvID.t -> CPS.lvar

  datatype path
    = Direct
    | Path of pathrep
    | Create of { function: CPS.function option, env: (LV.lvar * pathrep option) option }
  withtype pathrep
    (* Representing a path into the closure. In C notation, this path represent:
     *   base[rvia_n]...[rvia_0][final]  *)
    = {
      base: LV.lvar,
        (* the entry point *)
      rvia: (int * EnvID.t * D.object) list,
        (* a list of indices in _reverse_ order *)
      final: int,
        (* the final selection index *)
      len: int
        (* the length of the path, must be equal to `length rvia + 1` *)
    }

  fun pathToS Direct = "<direct>"
    | pathToS (Path {base, rvia, final, len=_}) =
        concat (LV.lvarName base
          :: map (fn (i, _, _) => "." ^ Int.toString i) (rev rvia)
          @  [".", Int.toString final])
    | pathToS (Create {function, env}) =
        concat (["{",
                (case function
                   of SOME f => LV.lvarName (#2 f)
                    | NONE => "KNOWN"), ","] @
                (case env
                   of NONE => []
                    | SOME (name, SOME pathrep) =>
                        [LV.lvarName name, ": ", pathToS (Path pathrep)]
                    | SOME (name, NONE) => [LV.lvarName name, "<direct>"]))

  fun pathLength (Create _) = 0
    | pathLength Direct = 0
    | pathLength (Path {len, ...}) = len

  fun mergePath (
        p1 as Path { len=l1, ... },
        p2 as Path { len=l2, ... }
      ) = if l1 < l2 then p1 else p2 (* prefer right when tied *)
    | mergePath ((Create _, p as Path _) | (p as Path _, Create _)) = p
    | mergePath (Create _, Create _) =
        raise impossible "There can't be two ways to get to a mut rec func"
    | mergePath (Direct, _) = Direct
    | mergePath (_, Direct) = Direct

  datatype value
    = Function of {
        code: D.code,
        env: D.environment,
        knowncode: CPS.function option,
        pkg: CPS.lvar option
      }
    | Value of CPS.cty

  fun tagInt i =
    CPS.NUM { ival=IntInf.fromInt i, ty={ sz=Target.defaultIntSz, tag=true }}

  val flt0 = CPS.REAL { rval=RealLit.zero false, ty=Target.defaultRealSz }

  fun freshLV lvar = LV.dupLvar lvar
  fun freshNLV (lvar, n) = lvar :: List.tabulate (n - 1, fn _ => freshLV lvar)

  fun sameF (f: CPS.function) (g: CPS.function) = LV.same (#2 f, #2 g)

  fun valueToS (Function { code, env, knowncode, pkg }) =
        concat [D.codeToS code, "(", D.envToS env, "...) pkg: ",
                (case pkg of NONE => "(none)" | SOME v => LV.lvarName v),
                " known code: ",
                (case knowncode of NONE => "(none)" | SOME f => LV.lvarName (#2
                f))]
    | valueToS (Value ty) = concat ["[V (", CPSUtil.ctyToString ty, ")]"]

  (* Decisions are global, but paths and available bindings depend on the
   * current function and on the selections emitted so far. *)
  structure Context :> sig
    type t

    val initial    : unit -> t
    val newContext : t * path LV.Map.map -> t

    val addfun : t * CPS.lvar * D.code * D.environment * CPS.function option -> t
    val addval : t * CPS.lvar * CPS.cty -> t
    val addenv : t * D.heap * EnvID.t * D.object -> t
    val addvar : t * CPS.lvar -> t
    val addaccess : t * path LV.Map.map -> t

    val protocolOf  : t * CPS.lvar -> value
    val expansionOf : t * CPS.lvar * int -> D.slot
    val isInScope : t * CPS.lvar -> bool
    val pathOf : t * CPS.lvar -> path

    val dump : TextIO.outstream * t -> unit
  end = struct

    datatype t = T of {
      access: path LV.Map.map,
        (* Paths to captured values from this function's environment. *)
      protocol: value LV.Map.map,
        (* How each value is expanded into code and environment arguments. *)
      inscope: LV.Set.set,
        (* Available bindings, which selections need not recreate. *)
      envs: D.object EnvID.Map.map
        (* Objects whose pointers have been brought into scope. Their fields
         * can provide additional paths to captured values. *)
    }

    fun initial () =
      T { access=LV.Map.empty, protocol=LV.Map.empty, inscope=LV.Set.empty,
          envs=EnvID.Map.empty }

    fun newContext (T {protocol, ...}, access) =
      T { access=access, protocol=protocol, inscope=LV.Set.empty,
          envs=EnvID.Map.empty }

    fun addfun (T {access, protocol, inscope, envs}, v, code, env, known) =
      T { access=access,
          protocol=LV.Map.insert
            (protocol, v, Function { code=code, env=env, knowncode=known, pkg=NONE }),
          inscope=inscope,
          envs=envs }

    fun addval (T {access, protocol, inscope, envs}, v, ty) =
      T { access=access,
          protocol=LV.Map.insert (protocol, v, Value ty),
          inscope=inscope,
          envs=envs }

    fun addenv (T {access, protocol, inscope, envs}, heap, e, obj) =
      T { access=access,
          protocol=protocol,
          inscope=LV.Set.add (inscope, varOfEnv e),
          envs=EnvID.Map.insert (envs, e, obj) }

    fun addvar (T {access, protocol, inscope, envs}, v) =
      T { access=access, protocol=protocol, inscope=LV.Set.add (inscope, v), envs=envs }

    fun mergeIntersect (NONE, _) = NONE
      | mergeIntersect (SOME path, NONE) = SOME path
      | mergeIntersect (SOME path1, SOME path2) =
          SOME (mergePath (path1, path2))

    fun addaccess (T {access, protocol, inscope, envs}, access') =
      T { access=LV.Map.mergeWith mergeIntersect (access, access'),
          protocol=protocol, inscope=inscope, envs=envs }

    fun protocolOf (T {protocol, ...}, v) = LV.Map.lookup (protocol, v)
         handle NotFound => raise impossible ("Not in scope: " ^ LV.lvarName v)

    fun isInScope (T {inscope, ...}, v) =
      LV.Set.member (inscope, v)

    fun pathOf (T {access, ...}, v) =
      case LV.Map.find (access, v)
        of SOME path => path
         | NONE => Direct

    fun dump (out, T {access, protocol, inscope, envs}) =
      let
        val p = app (fn s => TextIO.output (out, s))
        val cwm = String.concatWithMap
        fun paccess (v, path) =
          p ["  ", LV.lvarName v, " --> ", pathToS path, "\n"]
        fun pprotocol (v, proto) =
          p ["  ", LV.lvarName v, " --> [", valueToS proto, "]\n"]
      in
        p ["== Access ==\n"];
        LV.Map.appi paccess access;
        p ["== Protocol ==\n"];
        LV.Map.appi pprotocol protocol;
        p ["== Envs ==\n"];
        p ["[", cwm "," EnvID.toString (EnvID.Map.listKeys envs), "]\n"];
        p ["== InScope ==\n"];
        p ["[", cwm "," LV.lvarName (LV.Set.listItems inscope), "]\n"]
      end

    fun expansionOf (t, v, i) =
      (case protocolOf (t, v)
         of Function { code=_, env=D.Flat slots, knowncode=_, pkg=_ } =>
              (List.sub (slots, i)
               handle Subscript =>
                 raise impossible (concat [
                   "Invalid expansion #", Int.toString i, " of ",
                   LV.lvarName v, ": [",
                   String.concatWithMap "," D.slotToString slots, "]"
                 ]))
          | _ =>
              raise impossible (concat [
                "Invalid expansion: ", LV.lvarName v, " is not a function"
              ]))
      handle e => (ClosureUtil.DEBUG (fn out => dump (out, t)); raise e)
  end

  structure C = Context

  type env = C.t * D.t * W.ctx * S.t

  fun dump (out, (ctx, dec, web, syn): env) = (
    TextIO.output (out, "*** Context:\n");
    C.dump (out, ctx);
    TextIO.output (out, "\n*** Decision:\n");
    D.dumpTo (out, dec, syn);
    TextIO.output (out, "\n*** Web:\n");
    W.dumpTo (out, web);
    TextIO.output (out, "\n***\n")
  )

  fun funkindToTy ((CPS.CONT | CPS.KNOWN_CONT), tys) = CPS.CNTt tys
    | funkindToTy _ = CPS.FUNt

  fun slotToVar (D.Var (v, _)) = v
    | slotToVar _ = raise impossible "expect Var of Slot"

  fun slotToVal ctx (D.EnvID e) = (CPS.VAR (varOfEnv e), bogusTy)
    | slotToVal ctx (D.Var (v, ty)) = (CPS.VAR v, ty)
    | slotToVal ctx (D.Code f) = (CPS.LABEL (#2 f), CPS.FUNt)
    | slotToVal ctx (D.Expand (v, i, ty)) =
        slotToVal ctx (C.expansionOf (ctx, v, i) handle e => raise e)
    | slotToVal ctx (D.ExpandAny _) = raise impossible "unresolved any"
    | slotToVal ctx D.NullGP =
        (tagInt 0, CPS.NUMt { sz=Target.defaultIntSz, tag=true })
    | slotToVal ctx D.NullFP = (flt0, CPS.FLTt Target.defaultRealSz)

  (* envcp:
   * 1. polluted user: code is (#1).1
   * 2. polluted cont: code is #1
   * 3. singleton web: code is direct
   * 4. otherwise web: code is .1 if boxed, and #1 if unboxed
   *    FIXME: There really should be a way to communicate where the code is
   *    from the decision.
   *)

  fun slotToArg ctx (D.EnvID v) = (varOfEnv v, bogusTy)
    | slotToArg ctx (D.Var (v, ty)) = (v, ty)
    | slotToArg ctx (D.Expand (v, i, ty)) =
        slotToArg ctx (C.expansionOf (ctx, v, i) handle e => raise e)
    | slotToArg ctx (D.Code (k, n, _, tys, _)) = (n, funkindToTy (k, tys))
    | slotToArg ctx (D.ExpandAny _) = raise impossible "unresolved any"
    | slotToArg ctx D.NullGP = (LV.mkLvar (), bogusTy)
    | slotToArg ctx D.NullFP = (LV.mkLvar (), bogusFltTy)

  fun envargs (ctx: C.t, code: D.code, env: D.environment, kind)
    : (CPS.lvar * CPS.cty) list =
    let val funty = (case kind of Web.Cont => bogusCNTty (* FIXME *) | Web.User => CPS.FUNt)
        fun eraseSlotTy (v: LV.lvar, ty) = (v, eraseTy ty)
        val slots =
          (case env
             of D.Flat slots => map (eraseSlotTy o slotToArg ctx) slots
              | D.Boxed e => [(varOfEnv e, bogusTy)]
              | D.FlatAny _ => raise impossible "unresolved any")
        val codep =
          (case code
             of D.Pointer v => [(v, funty)]
              | D.SelectFrom _ => []
              | D.KnownPointer _ => []
              | D.Direct _ => [])
    in  codep @ slots
    end

  fun slotToTy (D.EnvID _)  = CPS.PTRt CPS.VPT
    | slotToTy (D.Var   (v, ty)) = ty
    | slotToTy (D.Expand (v, i, ty)) = ty
    | slotToTy (D.ExpandAny _) = raise impossible "unresolved any"
    | slotToTy (D.Code   f) = funkindToTy (#1 f, #4 f)
    | slotToTy D.NullGP     =  CPS.NUMt { sz=Target.defaultIntSz, tag=true }
    | slotToTy D.NullFP     =  CPS.FLTt Target.defaultRealSz

  fun singlevec #[f] = SOME f
    | singlevec _ = NONE
  (* fun singlevec _ = NONE *)

  fun singlelist NONE = NONE
    | singlelist (SOME [x]) = SOME x
    | singlelist _ = NONE
  (* fun singlevec _ = NONE *)

  fun checkWeb (repr, defs) : unit =
    let val (f, fs) =
          (case Vector.toList defs
             of [] => raise impossible "empty web"
              | (f :: fs) => (f, fs))
        fun getCodeEnv f =
          let val D.Closure {code, env} = CPS.FunMap.lookup (repr, f)
          in  (code, env)
          end
        fun checkCode (D.Direct _, D.Direct _) = ()
          | checkCode (D.Pointer _, D.Pointer _) = ()
          | checkCode (D.SelectFrom _, D.SelectFrom _) = ()
          | checkCode (D.KnownPointer _, D.KnownPointer _) = ()
          | checkCode _ = raise impossible "Inconsistent code pointer"
        fun checkEnv (D.Boxed _, D.Boxed _) = ()
          | checkEnv (D.Flat slots, D.Flat slots2) =
              if List.length slots = List.length slots2
                then ()
                else raise impossible
                  "checkWeb: inconsistent flat environment arities"
          | checkEnv (D.FlatAny e, D.FlatAny e2) =
              if EnvID.same (e, e2)
                then ()
                else raise impossible "FlatAny in a non-trivial web"
          | checkEnv _ = raise impossible "Flat Boxed"
        val (refcode, refenv) = getCodeEnv f
        val () =
          (case (refcode, refenv)
             of (D.Pointer _, D.Boxed _) => raise impossible "pointer - boxed"
              | (D.SelectFrom _, D.Flat _) => raise impossible "select - flat"
              | (D.KnownPointer _, D.Flat _) =>
                  raise impossible "known pointer - flat"
              | _ => ())
    in  List.app (fn g =>
          let val (code, env) = getCodeEnv g
          in  checkCode (code, refcode); checkEnv (env, refenv)
          end
        ) fs
    end

  fun knownCode (web: W.ctx, v) = singlelist (W.callee (web, v))

  fun webenv ((ctx, D.T {repr, ...}, web, syn): env, v) :
    Web.kind * D.code * D.environment * CPS.function option =
    (case Web.webOfVar (web, v)
       of SOME w =>
           (case Web.content w
              of { pollution=W.Escaped, kind=Web.Cont, ... } =>
                   (* Default cont *)
                   (W.Cont,
                    D.Pointer v,
                    D.Flat [D.Var (freshLV v, bogusTy),
                            D.Var (freshLV v, bogusTy),
                            D.Var (freshLV v, bogusTy)],
                    knownCode (web, v))
               | { pollution=W.Escaped, kind=Web.User, ... } =>
                   (W.User,
                    D.SelectFrom { env=0, selects=[0] },
                    D.Flat [D.Var (v, bogusTy)],
                    knownCode (web, v))
               | { pollution=(W.Clean|W.Boxed), defs, kind, ... } =>
                   let val f = Vector.sub (defs, 0)
                       val D.Closure {code, env} = CPS.FunMap.lookup (repr, f)
                       val code =
                         (case code
                            of D.Direct f => D.Direct f
                             | D.Pointer _ => D.Pointer v
                             | D.SelectFrom sel => D.SelectFrom sel
                             | D.KnownPointer f => D.KnownPointer f)
                       val env =
                         (case env
                            of D.Boxed e =>
                                 D.Boxed (EnvID.wrap v)
                             | D.Flat slots =>
                                 D.Flat
                                   (map (fn s => D.Var (freshLV v, slotToTy s))
                                        slots)
                            | D.FlatAny _ => raise impossible "unresolved any")
                   in  (kind, code, env, knownCode (web, v))
                   end)
        | NONE =>
           (case S.typeof syn v
              of CPS.CNTt _ =>
                   (Web.Cont,
                    D.Pointer v,
                    D.Flat [D.Var (freshLV v, bogusTy),
                            D.Var (freshLV v, bogusTy),
                            D.Var (freshLV v, bogusTy)],
                    NONE)
               | _ =>
                   (Web.User,
                    D.SelectFrom { env=0, selects=[0] },
                    D.Boxed (EnvID.wrap v),
                    NONE)))

  fun funkind (env as (_, dec, _, syn): env, function: CPS.function) =
    let val (kind, name, _, _, _) = function
        val D.T { repr, ... } = dec
        val D.Closure { code, ... } = CPS.FunMap.lookup (repr, function)
        fun directCall (D.Direct _) = true
          | directCall _ = false
    in  if directCall code (* orelse CPS.Set.all isCall uses *) then
          CPS.KNOWN
        else
          (case kind
             of CPS.KNOWN_CONT => CPS.KNOWN
              | CPS.CONT => CPS.CONT
              | CPS.ESCAPE => CPS.ESCAPE
              | _ =>
                  raise impossible
                    ("unexpected known function " ^ LV.lvarName (#2 function)))
    end

  datatype argorder
    = Normal (* envs before args *) | Inverted (* envs after args *)

  (* The argument order must be chosen the same way at a function definition
   * and at every call. For a known user function using the inverted
   * convention, the original arguments precede the environment arguments;
   * the normal convention puts the environment first. We consult the web
   * and the converted function kind rather than deciding independently from
   * the particular value at one call site.
   *)
  fun argorder (env as (_, _, web, _): env, v): argorder =
    case Option.map W.content (W.webOfVar (web, v))
      of NONE => Normal
       | SOME { pollution=W.Escaped, ... } => Normal
       | SOME { pollution=(W.Clean|W.Boxed), kind=W.User, defs, ... } =>
           (case funkind (env, Vector.sub (defs, 0))
              of CPS.KNOWN => Inverted
               | _ => Normal)
       | SOME _ => Normal

  val _ = slotToVar : D.slot -> CPS.lvar
  val _ = slotToVal : C.t -> D.slot -> CPS.value * CPS.cty

  (* Find shortest access paths from the function's environment slots.
   * We search by selection depth: todo holds the current level, and next
   * holds environments whose fields belong to the following level. Each
   * environment is expanded once, including environments shared by several
   * paths. mergePath chooses between paths to the same value. *)
  fun accessFrom (ctx: C.t, heap: D.heap, slots: D.slot list): path LV.Map.map =
    let val insert = LV.Map.insertWith mergePath
        fun select (e, obj, path, i) =
          case path
            of Direct =>
                 Path { base=varOfEnv e, rvia=[], final=i, len=1 }
             | Path { base, rvia, final, len } =>
                 Path {
                   base=base, rvia=(final, e, obj)::rvia, final=i, len=len + 1
                 }
             | Create _ => raise impossible
                 "accessFrom: cannot select from an unallocated closure"
        fun nexts (e, path, todo) =
          case EnvID.Map.find (heap, e)
            of SOME obj =>
                 List.foldri (fn (i, s, todo) =>
                   (s, select (e, obj, path, i)) :: todo
                 ) todo (D.objectSlots obj)
             | NONE => raise impossible
                 ("accessFrom: missing environment " ^ EnvID.toString e)
        fun bfs ([], [], access, _) = access
          (* Finish this level, including protocol expansions, before
           * following another heap selection. *)
          | bfs ([], next, access, visited) =
              let fun go ([], todo, visited) = (todo, visited)
                    | go ((e, path) :: next, todo, visited) =
                        (* BFS has already expanded a visited environment
                         * through a path of equal or smaller depth. *)
                        if EnvID.Set.member (visited, e) then
                          go (next, todo, visited)
                        else
                          go (next,nexts(e,path,todo),EnvID.Set.add(visited,e))
                  val (todo, visited) = go (next, [], visited)
              in  bfs (todo, [], access, visited)
              end
          | bfs ((s, path) :: todo, next, access, visited) =
              case s
                of D.Var (v, ty) =>
                     bfs (todo, next, insert (access, v, path), visited)
                 (* This resolves a component of the calling protocol, not a
                  * heap selection, so it stays at the current depth.
                  *)
                 | D.Expand (v, i, ty) =>
                     let val todo = (C.expansionOf (ctx, v, i), path) :: todo
                     in  bfs (todo, next, access, visited)
                     end
                 | D.ExpandAny _ => raise impossible "unresolved expand any"
                 | D.EnvID e =>
                     let val next = (e, path) :: next
                         (* Record access to the pointer independently of
                          * whether its fields have been visited. *)
                         val access = insert (access, varOfEnv e, path)
                     in  bfs (todo, next, access, visited)
                     end
                  | (D.NullGP|D.NullFP|D.Code _) =>
                     bfs (todo, next, access, visited)
        val _ =
          bfs : (D.slot * path) list * (EnvID.t * path) list *
                path LV.Map.map * EnvID.Set.set -> path LV.Map.map
        val roots = map (fn s => (s, Direct)) slots
    in  bfs (roots, [], LV.Map.empty, EnvID.Set.empty)
    end

  fun buildAccessMap (env: env, f: CPS.function, muts) : path LV.Map.map =
    let val (ctx, D.T { repr, heap, ... }, _, _) = env
        (* val roots  = CPS.FunMap.lookup (repr, f) *)
        fun slotToKey (D.Var (v, _)) = v
          | slotToKey (D.Expand (v, i, _)) =
              slotToKey (C.expansionOf (ctx, v, i) handle e => raise e)
          | slotToKey (D.ExpandAny _) = raise impossible "unresolved any"
          | slotToKey (D.EnvID e) = varOfEnv e
          | slotToKey D.NullGP = raise impossible "unexpected nullgp"
          | slotToKey D.NullFP = raise impossible "unexpected nullfp"
          | slotToKey (D.Code _) = raise impossible "unexpected code"
        val insert = LV.Map.insertWith mergePath
        val slots =
          (case C.protocolOf (ctx, #2 f)
             of Function {code, env, pkg, knowncode} =>
                  (case env
                     of D.Boxed e => [D.EnvID e]
                      | D.Flat slots => slots
                      | D.FlatAny _ => raise impossible "unresolved any")
              | Value _ => raise impossible
                  "buildAccessMap: expected function protocol")
          handle e => raise e
        val access = accessFrom (ctx, heap, slots)

        fun addSharedEnv (access, g: CPS.function, e: EnvID.t) =
          (* If the mutually recursive functions need a closure,
           * we create one from the base. *)
          let val otherClosure =
                if LV.Map.inDomain (access, slotToKey (D.EnvID e)) then
                  (* If there is only one escaping fun in this FIX, its closure
                   * could be flat. In this case, the other function must close
                   * over the flat closure. *)
                  NONE
                else
                  (* Otherwise, analyze the structure of the closure to
                   * determine what is the shared env *)
                (case EnvID.Map.lookup (heap, e)
                   of D.Record ([D.Code _, slot], _) => SOME (true, SOME slot)
                    | D.Record ([D.Code _], _) => SOME (true, NONE)
                    | D.Record ([slot as D.EnvID _], _) =>
                        (* This case arises due to single-callee optimization,
                         * where the code pointer is eliminated from the
                         * closure records. *)
                        SOME (false, SOME slot)
                    | _ =>
                        (ClosureUtil.DEBUG (fn out => dump (out, env));
                         raise impossible
                           ("unexpected repr " ^ LV.lvarName (#2 g))))
              (* REFACTOR: I don't really like the fact that we
               * are getting the name of the shared env via its
               * position. Maybe repr should be a map from
               * Group instead of functions, and a closure has a
               * list of functions. *)
          in  case otherClosure
                of NONE => access
                 | SOME (needscode, sharedEnv) =>
                     let val path =
                           Option.map (fn slot =>
                             (case LV.Map.lookup (access, slotToKey slot)
                                of Create _ =>
                                     raise impossible
                                       "unallocated shared environment"
                                 | Path path =>
                                     (slotToKey slot, SOME path)
                                 | Direct =>
                                     (slotToKey slot, NONE))
                           ) sharedEnv
                         val func = if needscode then SOME g else NONE
                     in  insert (access, varOfEnv e,
                           Create { function=func, env=path })
                     end
          end

        val access =
          foldl (fn (g, access) =>
            if sameF f g then
              access
            else
              let val D.Closure { code, env } = CPS.FunMap.lookup (repr, g)
              in  case (code, env)
                    of ((D.SelectFrom _ | D.KnownPointer _), D.Boxed e) =>
                         addSharedEnv (access, g, e)
                    | (D.Direct _, D.Boxed e) => access
                    | (_, D.Boxed _) => raise impossible
                       "buildAccessMap: unexpected boxed callee representation"
                    | _ => access
              end
            ) access muts
    in  access
    end

  fun addEnv (ctx, heap: D.heap, env: EnvID.t): C.t =
    let val naccess = accessFrom (ctx, heap, [D.EnvID env])
        val ctx = C.addvar (ctx, varOfEnv env)
        val ctx = C.addaccess (ctx, naccess)
    in  ctx
    end

  fun addVar (ctx , v: CPS.lvar): C.t =
    let val ctx = C.addvar (ctx, v)
        val ctx = C.addaccess (ctx, LV.Map.singleton (v, Direct))
    in  ctx
    end

  fun addInScope ((ctx, D.T {heap, ...}, _, _): env, v: CPS.lvar, ty): C.t =
    case EnvID.Map.find (heap, EnvID.wrap v) (* what is v? *)
       of SOME _ => addEnv (ctx, heap, EnvID.wrap v)
        | NONE => addVar (ctx, v)

  fun indexOf (pred: 'a -> bool) (xs: 'a list) : int =
    (case List.findi (fn (_, y) => pred y) xs
       of SOME (i, _) => i
        | NONE => raise Subscript)

  fun lookupTy ((_, _, _, syn): env) (value: CPS.value): CPS.cty =
    case value
      of CPS.VAR v => S.typeof syn v
       | CPS.LABEL _ =>
           raise impossible "lookupTy: unexpected code label before conversion"
       | CPS.NUM {ty, ...} => CPS.NUMt ty
       | CPS.ENUM _ => CPS.ENUMt
       | CPS.REAL {ty, ...} => CPS.FLTt ty
       | CPS.STRING _ => raise impossible "lookupTy: unexpected string literal"
       | CPS.VOID => raise impossible "lookupTy: unexpected void value"

  fun addtys (env: env) (values: CPS.value list): (CPS.value * CPS.cty) list =
    map (fn v => (v, lookupTy env v)) values


  (* A header is code with a hole for its continuation. Composing headers
   * lets us first make an environment pointer available, then select its
   * contents, and finally continue with the transformed expression. The
   * composition order is execution order: (h1 o h2) e puts h1 outside h2.
   *)
  type header = CPS.cexp -> CPS.cexp

  (* TODO: generate correct type for intermediate record selection *)
  fun pathToHdr (env: env, Path { base, rvia, final, ... }, name, cty) : C.t * header =
        let val (ctx, dec, web, syn) = env
            fun select (ctx, [], from, hdr) =
                  let fun h cexp =
                        CPS.SELECT (final, CPS.VAR from, name, cty, cexp)
                  in  (ctx, hdr o h)
                  end
              | select (ctx, (i, e, obj)::via, from, hdr) =
                  let val name = varOfEnv e
                      fun h cexp =
                        CPS.SELECT (i, CPS.VAR from, name, bogusTy, cexp)
                      val ctx = addInScope ((ctx, dec, web, syn), name, bogusTy)
                  in  select (ctx, via, name, hdr o h)
                  end
        in  select (ctx, rev rvia, base, Fn.id)
        end
    | pathToHdr ((ctx, _, _, _): env, Create { function, env }, name, cty) =
        let fun accesspath [] = CPS.OFFp 0
              | accesspath (i :: is) = CPS.SELp (i, accesspath is)
            val fields =
              (case env
                 of SOME (name, SOME { base, rvia, final, len=_ }) =>
                      [(CPS.VAR base,
                        accesspath (revAppend (map #1 rvia, [final])))]
                  | SOME (name, NONE) =>
                      [(CPS.VAR name, CPS.OFFp 0)]
                  | NONE => [])
            val fields =
              (case function
                 of SOME f =>
                      (CPS.LABEL (#2 f), CPS.OFFp 0) :: fields
                  | NONE => fields)
            val () =
              if List.null fields then
                raise impossible "Closure: impossible empty other closure"
              else ()
            fun hdr cexp =
              CPS.RECORD (CPS.RK_ESCAPE, fields, name, cexp)
        in  (ctx, hdr)
        end
    | pathToHdr ((ctx, _, _, _): env, Direct, name, cty) = (ctx, Fn.id)

  fun pathToAccessPath (
      env as (ctx, dec, web, syn): env,
      Path { base, rvia, final, len }, name
    ) : C.t * header * CPS.value * CPS.accesspath =
        (case rvia
           of [] => (ctx, Fn.id, CPS.VAR base, CPS.SELp (final, CPS.OFFp 0))
            | (i, e, obj) :: rvia  =>
                let val name = varOfEnv e
                    val path = Path { base=base, rvia=rvia, final=i, len=len-1 }
                    val (ctx, hdr) = pathToHdr (env, path, name, bogusTy)
                    val ctx = addInScope ((ctx, dec, web, syn), name, bogusTy)
                in  (ctx, hdr, CPS.VAR name, CPS.SELp (final, CPS.OFFp 0))
                end)
    | pathToAccessPath (env, p, name) =
        let val (ctx, hdr) = pathToHdr (env, p, name, bogusTy)
        in  (ctx, hdr, CPS.VAR name, CPS.OFFp 0)
        end

  val pathToHdr =
    fn (env, path, name, cty) =>
      if !Config.warnPath then
        (if pathLength path > 3 then
          print ("Warning: long path " ^ LV.lvarName name ^ " : " ^ pathToS path ^ "\n")
         else
           ();
         pathToHdr (env, path, name, cty))
      else pathToHdr (env, path, name, cty)

  fun fixaccess1 (env: env, CPS.VAR v, ty) : header * env =
        let val (ctx, dec, web, syn) = env
        in  if C.isInScope (ctx, v) then
              (Fn.id, env)
            else
              let val path = C.pathOf (ctx, v)
                  val (ctx, hdr) = pathToHdr (env, path, v, ty)
              in  (hdr, (addInScope ((ctx, dec, web, syn), v, ty), dec, web, syn))
              end
        end
    | fixaccess1 (env: env, _: CPS.value, _) = (Fn.id, env)

  fun fixaccess (env: env, values: (CPS.value * CPS.cty) list) : header * env =
    List.foldl (fn ((v, ty), (hdr, env)) =>
      let val (hdr', env) = fixaccess1 (env, v, ty)
      in  (hdr o hdr', env)
      end) (fn cexp => cexp, env) values

  fun fixfield1 (env: env, CPS.VAR v)
    : header * env * CPS.value * CPS.accesspath =
        let val (ctx, dec, web, syn) = env
        in  if C.isInScope (ctx, v) then
              (fn cexp => cexp, env, CPS.VAR v, CPS.OFFp 0)
            else
              let val path = C.pathOf (ctx, v)
                  val (ctx, hdr, base, ap) = pathToAccessPath (env, path, v)
              in  (hdr, (ctx, dec, web, syn), base, ap)
              end
        end
    | fixfield1 (env: env, v as _) = (fn e => e, env, v, CPS.OFFp 0)

  fun fixfields (env: env, values: CPS.value list)
    : header * env * (CPS.value * CPS.accesspath) list =
    List.foldr (fn (v, (hdr, env, fields)) =>
      let val (hdr', env, base, ap) = fixfield1 (env, v)
      in  (hdr o hdr', env, (base, ap) :: fields)
      end
    ) (fn e => e, env, []) values

  fun fixrecord (env: env, kind: CPS.record_kind, values: (CPS.value * CPS.cty) list)
    : header * env * (CPS.value * CPS.accesspath) list =
    case kind
      of (CPS.RK_RAWBLOCK | CPS.RK_FCONT) =>
           let val (hdr, env) = fixaccess (env, values)
           in  (hdr, env, map (fn (v, _) => (v, CPS.OFFp 0)) values)
           end
       | _ => fixfields (env, map #1 values)

  fun reckindOf CPS.CONT = CPS.RK_CONT
    | reckindOf CPS.KNOWN = CPS.RK_KNOWN
    | reckindOf _ = CPS.RK_ESCAPE

  fun allocate1 (
    kind: CPS.fun_kind,
    env as (ctx, dec, _, syn): env,
    e: EnvID.t
  ) : header * env =
    let val D.T { heap, ... } = dec
        val object = EnvID.Map.lookup (heap, e)
        (* FIXME: if there is mutbox to allocate, need to allocate here *)
        val (ptrs, raws, recKind) =
          case object
            of D.Record (slots, _) => (slots, [], reckindOf kind)
             | D.RawBlock (slots, rk) => ([], slots, rk)
             | D.MixedBlock (ptrs, raws, _) =>
                 (ptrs, raws, CPS.RK_MIXED {
                   ptrLen=length ptrs, rawLen=length raws
                 })
        (* Raw fields need typed selections; record access paths perform
         * uniform loads and cannot supply floating-point values. *)
        val (rawHdr, env, rawFields) =
          fixrecord (env, CPS.RK_RAWBLOCK, map (slotToVal ctx) raws)
        val (ptrHdr, env as (ctx, dec, web, syn), fields) =
          fixfields (env, map (#1 o slotToVal ctx) ptrs)
        val fields = fields @ rawFields
        val hdr = rawHdr o ptrHdr
        val name = varOfEnv e
        val hdr =
          if null fields then
            (* The "closure" is empty. It's a CFA-known function, but not
             * syntactically known, function without free variables. The closure
             * is never selected from, so we bind it to a unit. *)
            (fn cexp =>
              hdr (CPS.PURE (CPS.P.CAST, [tagInt 0], name, bogusTy, cexp)))
          else
            (fn cexp => hdr (CPS.RECORD (recKind, fields, name, cexp)))
    in  (hdr, (addInScope ((ctx, dec, web, syn), name, bogusTy), dec, web, syn))
    end

  fun allocate (kind: CPS.fun_kind, env: env, es: EnvID.t list) : header * env =
    List.foldl (fn (e, (hdr, env)) =>
      let val (hdr', env) = allocate1 (kind, env, e)
      in  (hdr o hdr', env)
      end) (fn cexp => cexp, env) es

  (* Expansion must agree at definitions and uses. A source argument that
   * denotes a spread closure becomes several arguments, with corresponding
   * types and protocol entries. expandargs handles the binding side;
   * expandval handles the value side. The original CPS parameter count is
   * therefore not the count seen by the backend.
   *)
  fun expandargs (env: env, args: CPS.lvar list, tys: CPS.cty list)
    : CPS.lvar list * CPS.cty list * env =
    let val (ctx, dec as D.T {repr, ...}, web, syn) = env
        fun dupN (n, []) = ([], [])
          | dupN (n, ty :: tys) =
              let val (names, tys) =
                    ListPair.unzipMap (fn ty => (freshLV n, ty)) tys
              in  (n :: names, ty :: tys)
              end
        fun expand (x, ty, (args, ts, ctx)) =
          (case ty
             of (CPS.FUNt | CPS.CNTt _) =>
                  let val (kind, code, environ, known) = webenv (env, x)
                      val ctx = C.addfun (ctx, x, code, environ, known)
                      val newargs = envargs (ctx, code, environ, kind)
                      val (xs, tys) = ListPair.unzip newargs
                  in  (xs @ args, tys @ ts, ctx)
                  end
              | _ => (* this is not a function *)
                  (x :: args, ty :: ts, C.addval (ctx, x, ty)))
        val (args, tys, ctx) = ListPair.foldr expand ([], [], ctx) (args, tys)
    in  (args, tys, (ctx, dec, web, syn))
    end

  fun expandval (env: env, values: CPS.value list) : (CPS.value * CPS.cty) list =
    let val (ctx, _, _, syn) = env
        fun cvt (CPS.VAR v) =
          (case C.protocolOf (ctx, v) handle e => raise e
             of Function { code, env, knowncode, ... } =>
                  let val slots =
                        (case env
                           of D.Boxed e => [(CPS.VAR (varOfEnv e), bogusTy)]
                            | D.Flat slots => map (slotToVal ctx) slots
                            | D.FlatAny slots =>
                                raise impossible "unresolved any")
                      val cd =
                        (case (code, knowncode)
                           of (D.Pointer _, SOME f) =>
                                [(CPS.LABEL (#2 f), S.typeof syn (#2 f))]
                            | (D.Pointer v, NONE) =>
                                [(CPS.VAR v, S.typeof syn v)]
                            | _ => [])
                  in  cd @ slots
                  end
              | Value ty => [(CPS.VAR v, ty)])
          | cvt value = [(value, lookupTy env value)]
        fun collect (v, vs) = (cvt v @ vs)
    in  foldr collect [] values
    end

  fun fixaccess' (env: env, values: CPS.value list)
    : CPS.value list * header * env =
    let val args = expandval (env, values)
        val () = if List.length args <> List.length values then
                   raise impossible "Expansion different length"
                 else
                   ()
        val (hdr, env) = fixaccess (env, args)
    in  (map #1 args, hdr, env)
    end

  fun fixaccess1' (env: env, value: CPS.value) =
    let val (values, hdr, env) = fixaccess' (env, [value])
    in  (List.hd values, hdr, env)
    end

  fun fixrecord' (env: env, rk: CPS.record_kind, values: CPS.value list)
    : (CPS.value * CPS.accesspath) list * header * env =
    let val args = expandval (env, values)
        val () = if List.length args <> List.length values then
                   raise impossible "Expansion different length"
                 else
                   ()
        val (hdr, env, fields) = fixrecord (env, rk, args)
    in  (fields, hdr, env)
    end

  fun addvar (e as (ctx, dec, web, syn): env, name: CPS.lvar, CPS.FUNt): env =
        (* CNT is not going to be here *)
        let val (kind, code, environ, known) = webenv (e, name)
            val ctx = C.addfun (ctx, name, code, environ, known)

            (* CHECKING *)
            val newargs = envargs (ctx, code, environ, kind)
            val () = if List.length newargs <> 1 then
                       (ClosureUtil.DEBUG (fn out =>
                         app (fn s => TextIO.output (out, s))
                           ["selecting to ", LV.lvarName name,
                            " expects calling convention: ",
                            D.closureToS
                              (D.Closure {code=code, env=environ}),
                            "\n"]);
                        raise impossible
                          "addvar: expected a single-slot protocol")
                      else
                        ()
            (* END CHECKING *)
        in  (ctx, dec, web, syn)
        end
   | addvar ((ctx, dec, web, syn), name, ty) =
        (C.addval (ctx, name, ty), dec, web, syn)

  (* Return if the known callee and the arguments have different arities. This
   * is still "sound" CPS because FLINT introduces dynamic tests for different
   * function representations that look like:
   *   if type_code = threeargs then
   *     f(a, b, c)
   *   else if type_code = twoargs then
   *     f(a, b)
   *   else
   *     f(a)
   * If the CFA concludes that only one function can ever flow to f, we
   * may turn a call to f into a direct call, even in a branch incompatible
   * with that function's representation. That branch cannot be taken for
   * this callee, but the backend still requires its call to have a valid
   * calling convention. We replace the incompatible call with an infinite
   * loop instead of emitting a direct call with the wrong argument count
   * (see `infiniteLoop`).
   *
   * An example that triggers this behavior is a polymorphic recursive code:
   *
   *   fun go (f : 'a -> int, x : 'a) : int =
   *     (Unsafe.cast go : ('a list -> int) * 'a list -> int) (fn _ => f x, [])
   *
   * The loop gives us a well-formed terminal expression without inventing a
   * result or a return continuation. An explicit "unreachable" expression
   * in the IR would let us state the intention more directly.
   *)
  fun incompatibleCall (code, knowncode, args) =
    let val known =
          case code
            of (D.Direct f | D.KnownPointer f) => SOME f
             | _ => knowncode
    in  case known
          of SOME (_, _, formals, _, _) =>
               (* These are the original CPS arities, before closeApp adds
                * environment arguments and expands closure arguments. *)
               List.length args <> List.length formals
           | NONE => false
    end

  (* Generate the following expression:
   *    known loop() = loop()
   *    in loop()
   *)
  fun infiniteLoop () : CPS.cexp =
    let val loop = LV.namedLvar (Symbol.varSymbol "loop")
        fun call () = CPS.APP (CPS.mkLabel (), CPS.LABEL loop, [])
    in  CPS.FIX ([(CPS.KNOWN, loop, [], [], call ())], call ())
    end

  fun closefun (env: env, functions) (f as (fk, name, args, tys, body)) =
    let val (ctx, dec as D.T {repr, ...}, web, syn) = env
        val D.Closure { code, env } = CPS.FunMap.lookup (repr, f)
        val (envs, envtys) =
          (case env
             of D.Boxed e => ([varOfEnv e], [bogusTy])
              | D.Flat slots => ListPair.unzipMap (slotToArg ctx) slots
              | D.FlatAny e => raise impossible "unresolved any")
        val insideenv = env
          (* (case env *)
          (*    of D.Boxed e => D.Boxed e *)
          (*     | D.Flat slots => *)
          (*         let *)
          (*             (1* val slots = *1) *)
          (*             (1*   ListPair.mapEq (fn (D.Null, v) => D.Var (v, bogusTy) *1) *)
          (*             (1*                    | (s, _) => s) (slots, envs) *1) *)
          (*         in  D.Flat slots *)
          (*         end) *)
        val env =
          let val ctx =  C.addfun (ctx, #2 f, code, insideenv, SOME f)
              val accessMap = buildAccessMap ((ctx, dec, web, syn), f, functions)
              val ctx = C.newContext (ctx, accessMap)
              val ctx =
                foldl (fn (v, ctx) =>
                  addInScope ((ctx, dec, web, syn), v, bogusTy)
                ) ctx envs
          in  (ctx, dec, web, syn)
          end
        val (args, tys, env) = expandargs (env, args, tys)
        (* LINK *)
        val fk = funkind (env, f)
        val (args, tys) =
          (case (fk, argorder (env, #2 f))
             of (CPS.KNOWN, Inverted) => (args @ envs, tys @ envtys)
              | (CPS.KNOWN, Normal) =>
                  raise impossible
                    "closefun: known function needs inverted arguments"
              | (_, Normal) =>
                  (freshLV name :: envs @ args, bogusTy :: envtys @ tys)
              | (_, Inverted) =>
                  (freshLV name :: args @ envs, bogusTy :: tys @ envtys))
        val () = ClosureUtil.DEBUG (fn out =>
          app (fn s => TextIO.output (out, s))
            ["IN FUNCTION ", LV.lvarName name, "\n"])
    in  (fk, name, args, tys, close (env, body))
    end
  and close (env, cexp as CPS.FIX (bindings, exp)) =
        let val group = G.fromExp cexp
            val D.T { allo, repr, ... } = #2 env
            val envs  = Option.getOpt (G.Map.find (allo, group), [])
            val fixkind = funkind (env, List.hd bindings)
            val (allocateHdr, env) = allocate (fixkind, env, envs)
            fun addproto (f, (ctx, dec, syn, web)) =
              let val D.Closure { code, env } = CPS.FunMap.lookup (repr, f)
              in  (C.addfun (ctx, #2 f, code, env, SOME f), dec, syn, web)
              end
            val env = foldl addproto env bindings
            val bindings = map (closefun (env, bindings)) bindings
            (* val () = app print ["AFTER FIX ", String.concatWithMap "," *)
            (* (LV.lvarName o #2) bindings, "\n"] *)
            (* val () = C.dump (#1 env) *)
            (* val () = print "\n" *)
        in  CPS.FIX (bindings, allocateHdr (close (env, exp)))
        end
    | close (env as (ctx, dec, web, syn), CPS.APP (_, CPS.VAR f, args)) =
        let val (code, environ, knowncode) =
              (case C.protocolOf (ctx, f)
                 of Value _ =>
                      let val (_, code, environ, knowncode) = webenv (env, f)
                      in  (code, environ, knowncode)
                      end
                  | Function { code, env, knowncode, ... } =>
                      (code, env, knowncode))
              handle e => raise e
        in  if incompatibleCall (code, knowncode, args) then
              infiniteLoop ()
            else
              closeApp (env, f, args, code, environ, knowncode)
        end
    | close (env as (ctx, dec, web, syn), CPS.APP (label, _, args)) =
        raise impossible "calling non-var functions"
    | close (env, CPS.RECORD (rk, fields, x, exp)) =
        let val (fields, hdr, env) = fixrecord' (env, rk, map #1 fields)
            val env = addvar (env, x, CPS.rPtrTy (List.length fields))
        in  hdr (CPS.RECORD (rk, fields, x, close (env, exp)))
        end
    | close (env, CPS.SELECT (i, v, x, ty, exp)) =
        let val (v, hdr, env) = fixaccess1' (env, v)
            val env = addvar (env, x, ty)
        in  hdr (CPS.SELECT (i, v, x, ty, close (env, exp)))
        end
    | close (env, CPS.OFFSET _) = raise impossible "Offset"
    | close (env, CPS.SWITCH (v, x, exps)) =
        let val (v, hdr, env) = fixaccess1' (env, v)
        in  hdr (CPS.SWITCH (v, x, map (fn e => close (env, e)) exps))
        end
    | close (env, CPS.BRANCH (br, args, x, exp1, exp2)) =
        let val (args, hdr, env) = fixaccess' (env, args)
        in  hdr (CPS.BRANCH (br, args, x,
                   close (env, exp1), close (env, exp2)))
        end
    | close (env, CPS.SETTER (st, args, label, exp)) =
        let val (args, hdr, env) = fixaccess' (env, args)
        in  hdr (CPS.SETTER (st, args, label, close (env, exp)))
        end
    | close (env, CPS.LOOKER (lk, args, x, ty, exp)) =
        let val (args, hdr, env) = fixaccess' (env, args)
            val env = addvar (env, x, ty)
        in  hdr (CPS.LOOKER (lk, args, x, ty, close (env, exp)))
        end
    | close (env, CPS.ARITH (ar, args, x, ty, exp)) =
        let val (args, hdr, env) = fixaccess' (env, args)
            val env = addvar (env, x, ty)
        in  hdr (CPS.ARITH (ar, args, x, ty, close (env, exp)))
        end
    | close (env, CPS.PURE (pr, args, x, ty, exp)) =
        let val (args, hdr, env) = fixaccess' (env, args)
            val env = addvar (env, x, ty)
        in  hdr (CPS.PURE (pr, args, x, ty, close (env, exp)))
        end
    | close (env, CPS.RCC (b, name, ty, args, rets, exp)) =
        let val (args, hdr, env) = fixaccess' (env, args)
            val env = foldl (fn ((v, ty), env) => addvar (env, v, ty)) env rets
        in  hdr (CPS.RCC (b, name, ty, args, rets, close (env, exp)))
        end

  and closeApp (env as (ctx, dec, web, syn), f, args, code, environ, knowncode)=
    let val args = expandval (env, args)
        val (hdr, env) = fixaccess (env, args)
        val mklab = CPS.mkLabel
        val label = CPS.LABEL o (#2: CPS.function -> CPS.lvar)
        val var = CPS.VAR
        val envargs =
          (case environ
             of D.Boxed e => [(var (varOfEnv e), bogusTy)]
              | D.Flat slots => map (slotToVal ctx) slots
              | D.FlatAny _ => raise impossible "unresolved any")
        val (hdr', env) = fixaccess (env, envargs)
        val args =
          (case argorder (env, f)
             of Normal => envargs @ args
              | Inverted => args @ envargs)
        val args = map #1 args
        val hdr = hdr o hdr'
    in  case (code, knowncode)
          of (D.Direct f, _) =>
               hdr (CPS.APP (mklab (), label f, args))
           | (D.Pointer f, NONE) =>
               let val (hdr', env) = fixaccess1 (env, var f, S.typeof syn f)
                   val call = CPS.APP (mklab (), var f, var f :: args)
               in  hdr (hdr' call)
               end
           | ((D.KnownPointer f, _) | (D.Pointer _, SOME f)) =>
               let val call = CPS.APP (mklab (), label f, label f :: args)
               in  hdr call
               end
           | (D.SelectFrom { env=idx, selects }, NONE) =>
               let val name = freshLV f
                   val ty = S.typeof syn f
                   val clos =
                     (case List.sub (envargs, idx)
                        of (CPS.VAR v, _) => v
                         | _ => raise impossible "selecting from a nonptr")
                   val final =
                     case selects
                       of [i] => i
                        | _ => raise impossible
                            ("closeApp: expected a single "
                             ^ "code-pointer selection")
                   val (ctx, hdr') =
                     pathToHdr (env,
                       Path {base=clos, rvia=[], final=final, len=1},
                       name, ty)
                   val call = CPS.APP (mklab (), var name, var name::args)
               in  hdr (hdr' call)
               end
           | (D.SelectFrom _, SOME f) =>
               let val call =
                     CPS.APP (mklab (), label f, label f :: args)
               in  hdr call
               end
    end

  (* Unused, for debugging unsound closure conversion *)
  fun dummyExn (source: string) : header * CPS.function =
    let fun mkfield value = (value, CPS.OFFp 0)
        fun encode (c: char) = mkfield (tagInt (Char.ord c))
        val datafields = map encode (explode source) @ [encode #"\000"]
        val raiseExn = LV.namedLvar (Symbol.varSymbol "raiseExn")
        val exnCode = LV.namedLvar (Symbol.varSymbol "code")
        val exnName = LV.namedLvar (Symbol.varSymbol "name")
        val data = LV.namedLvar (Symbol.varSymbol "data")
        val theExn = LV.namedLvar (Symbol.varSymbol "exn")
        val closure = LV.namedLvar (Symbol.varSymbol "closure")
        val cont = LV.namedLvar (Symbol.varSymbol "cont")
        val cont1 = LV.namedLvar (Symbol.varSymbol "cont")
        val cont2 = LV.namedLvar (Symbol.varSymbol "cont")
        val cont3 = LV.namedLvar (Symbol.varSymbol "cont")
        val hdlr = LV.namedLvar (Symbol.varSymbol "hdlr")
        val hdlrptr = LV.namedLvar (Symbol.varSymbol "hdlrptr")
        fun bogt _ = CPSUtil.BOGt
        val args = [ LV.mkLvar (), closure, cont, cont1, cont2, cont3, LV.mkLvar () ]
        val f: CPS.function =
          (CPS.ESCAPE, raiseExn, args, map bogt args,
           CPS.RECORD (CPS.RK_RECORD, (mkfield (tagInt 0) :: datafields), theExn,
           CPS.LOOKER (CPS.P.GETVAR, [], hdlr, CPS.FUNt,
           CPS.SELECT (0, CPS.VAR hdlr, hdlrptr, CPS.FUNt,
           CPS.APP (CPS.mkLabel (), CPS.VAR hdlrptr, map CPS.VAR [hdlrptr, hdlr, cont, cont1, cont2, cont3, theExn])))))
    in  (fn cps => CPS.FIX ([f], cps), f)
    end

  fun reviseDec (D.T {repr, allo, heap}: D.t, raiseExn: CPS.function): D.t =
    let fun revise (D.Closure {code, env}, heap) =
          (case (code, env)
             of (D.KnownPointer _, D.Boxed envid) =>
                  (case EnvID.Map.lookup (heap, envid)
                     of D.Record (D.Code c :: _, _) =>
                          if not (LV.same (#2 c, #2 raiseExn)) then
                            raise impossible "reviseDec: code pointer"
                          else
                            heap
                      | D.Record (slots, shared) =>
                          EnvID.Map.insert (heap, envid,
                            D.Record (D.Code raiseExn :: slots, shared)
                          )
                      | _ => heap)
              | _ => heap)

        val heap = CPS.FunMap.foldl revise heap repr
    in  D.T {repr=repr, allo=allo, heap=heap}
    end

  fun transform ((fk, name, args, tys, body): CPS.function, dec, web, syn) =
    let val () = ClosureUtil.DEBUG (fn out =>
          let val D.T { repr, ... } = dec
          in  W.fold (fn (id, t, ()) =>
                case W.pollution t
                  of W.Escaped => ()
                   | _ => checkWeb (repr, W.defs t)
              ) () web
          end)
        val ctx = C.initial ()
        val (ctx, args, tys) =
          (case (args, tys)
             of (ret::args, (cnt as CPS.CNTt _)::tys) =>
                  let val link = freshLV name
                      val clos = freshLV name
                      val cs = [freshLV ret, freshLV ret, freshLV ret]
                      val cstys = [bogusTy, bogusTy, bogusTy]
                      val ctx = C.addfun
                        (ctx, ret, D.Pointer ret,
                         D.Flat (ListPair.mapEq D.Var (cs, cstys)), NONE)
                      val ctx = ListPair.foldlEq
                        (fn (v, ty, ctx) => C.addval (ctx, v, ty))
                        ctx (args, tys)
                  in  (ctx, link::clos::ret::cs@args,
                            bogusTy::bogusTy::cnt::cstys@tys)
                  end
              | _ => raise impossible "no return in top level")
         val env = (ctx, dec, web, syn)
    in  (fk, name, args, tys, close (env, body))
    end
end

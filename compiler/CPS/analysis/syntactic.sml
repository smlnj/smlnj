(* syntactic.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * A one-pass algorithm to gather information about the CPS IR.
 *)

structure SyntacticInfo :> sig
  structure Group : sig
    (* a group is represented by the label of the letfun *)
    type t

    val fromExp : CPS.cexp -> t
      (* get the group bound by a FIX *)
    val wrap : CPS.label -> t
      (* wrap a FIX label as a group *)
    val unwrap : t -> CPS.label
      (* get the group's FIX label *)
    val toString : t -> string
      (* format a group name *)
    val equal : t * t -> bool
      (* test whether two groups are the same *)

    structure Map : ORD_MAP where type Key.ord_key = t
    structure Set : ORD_SET where type Key.ord_key = t
    structure Tbl : MONO_HASH_TABLE where type Key.hash_key = t
    structure MonoSet : MONO_HASH_SET where type Key.hash_key = t
  end

  type t
  exception SyntacticInfo

  val calculate     : CPS.function -> t
    (* collect the info *)
  val typeof        : t -> CPS.lvar -> CPS.cty
    (* look up the CPS type for a variable *)
  val defSite       : t -> CPS.lvar -> CPS.function
    (* defSite x is the enclosing function of x *)
  val useSites      : t -> CPS.lvar -> CPS.FunSet.set
    (* return the functions immediately containing uses of this variable *)
  val usePoints     : t -> CPS.lvar -> CPS.Set.set
    (* return the expressions that use this variable *)
  val knownFun      : t -> CPS.lvar -> CPS.function option
    (* look up a function binding *)
  val isTopLevel    : t -> CPS.function -> bool
    (* test whether this is the top-level function *)
  val binderOf      : t -> CPS.function -> CPS.function option
    (* return the enclosing function, or NONE for the top-level function *)
  val userBinderOf  : t -> CPS.function -> CPS.function option
    (* find the enclosing user function *)
  val fv            : t -> CPS.function -> LambdaVar.Set.set
    (* get the free variables, including names from the recursive group *)
  val groupOf       : t -> CPS.function -> Group.t
    (* get the function's recursive group *)
  val groupOfExp    : t -> CPS.cexp -> Group.t
    (* get the group bound by a FIX *)
  val depthOf       : t -> CPS.function -> int
    (* return the function nesting depth, with the top level at zero *)
  val groupFV       : t -> Group.t -> LambdaVar.Set.set
    (* get the group's free variables, excluding its own names *)
  val isContGroup   : t -> Group.t -> bool
    (* test whether the group consists of (a single) continuation *)
  val groupFun      : t -> Group.t -> CPS.function vector
    (* get the functions in a group *)
  val groupExp      : t -> Group.t -> CPS.cexp
    (* get the FIX that binds this group *)
  val enclosing     : t -> CPS.cexp -> CPS.function
    (* find the enclosing function of an expression *)
  val enclosingUser : t -> CPS.cexp -> CPS.function
    (* find the enclosing user function of an expression *)
  val returnCont    : t -> CPS.cexp -> CPS.lvar option
    (* get the enclosing user function's return continuation, if any *)
  val appF          : t -> (CPS.function -> unit) -> unit
    (* visit each nested function, excluding the top-level function *)
  val foldF         : t -> (CPS.function * 'a -> 'a) -> 'a -> 'a
    (* fold over the nested functions, excluding the top-level function *)
  val appV          : t -> (CPS.lvar -> unit) -> unit
    (* visit each variable binding *)
  val foldV         : t -> (CPS.lvar * 'a -> 'a) -> 'a -> 'a
    (* fold over the variable bindings *)
  val appApp        : t -> ((CPS.label * CPS.value * CPS.value list) -> unit) -> unit
    (* visit each call *)
  val foldApp       : t -> ((CPS.label * CPS.value * CPS.value list) * 'a -> 'a)
                       -> 'a -> 'a
    (* fold over the calls *)
  val appExp        : t -> (CPS.cexp -> unit) -> unit
    (* visit each expression *)
  val foldExp       : t -> (CPS.cexp * 'a -> 'a) -> 'a -> 'a
    (* fold over the expressions *)
  val functions     : t -> CPS.function vector
    (* return all nested functions, excluding the top-level function *)
  val groups        : t -> Group.t vector
    (* get all recursive groups *)
  val topLevel      : t -> CPS.function
    (* get the top-level function *)
  val numVars       : t -> int
    (* count recorded bindings; the top-level function's name is excluded *)
  val numFuns       : t -> int
    (* count nested functions, excluding the top-level function *)
  val dump          : t -> unit
    (* print the syntactic information *)
end = struct
  structure Group :> sig
    (* a group is represented by the label of the letfun *)
    type t

    val fromExp : CPS.cexp -> t
    val wrap : CPS.label -> t
    val unwrap : t -> CPS.label
    val toString : t -> string
    val equal : t * t -> bool

    structure Map : ORD_MAP where type Key.ord_key = t
    structure Set : ORD_SET where type Key.ord_key = t
    structure Tbl : MONO_HASH_TABLE where type Key.hash_key = t
    structure MonoSet : MONO_HASH_SET where type Key.hash_key = t
  end = struct
    structure LV = LambdaVar

    type t = CPS.label

    fun fromExp (exp as CPS.FIX _) = CPS.labelOf exp
      | fromExp _ = raise Fail "Group: Not a fix"

    fun wrap x = x
    fun unwrap x = x
    val toString = LV.lvarName
    val equal = LV.same

    structure Map = LV.Map
    structure Set = LV.Set
    structure Tbl = LV.Tbl
    structure MonoSet = HashSetFn(LV.Tbl.Key)

  end

  structure LV = LambdaVar

  type var_info = { ty: CPS.cty, def: CPS.function, uses: CPS.Set.set,
                    knownfun: CPS.function option }
  type fun_info = { binder: CPS.function, fv: LV.Set.set,
                    group: Group.t, depth: int }
  type exp_info = { enclosing: CPS.function }
  type grp_info = { functions: CPS.function vector, fv: LV.Set.set,
                    exp: CPS.cexp }

  datatype t = T of {
    funTbl: fun_info CPS.FunTbl.hash_table,
    varTbl: var_info LV.Tbl.hash_table,
    expTbl: exp_info CPS.Tbl.hash_table,
    grpTbl: grp_info Group.Tbl.hash_table,
    functions: CPS.function vector,
    groups: Group.t vector,
    lam0: CPS.function
  }

  (* get the CPS type of a function binding *)
  fun kindToCty ((CPS.CONT | CPS.KNOWN_CONT), tys) = CPS.CNTt tys
    | kindToCty _ = CPS.FUNt

  (* val add = LV.Set.add *)
  (* val subtract = LV.Set.subtract *)
  (* fun subtracts (set, xs) = foldr LV.Set.subtract' set xs *)
  (* fun addV (m, CPS.VAR v) = add (m, v) *)
  (*   | addV (m, _) = m *)
  (* fun addVs (m, vs) = foldr (fn (v, m) => addV (m, v)) m vs *)

  exception SyntacticInfo
  fun calculate (cps: CPS.function) : t =
    let
      val funTbl = CPS.FunTbl.mkTable (32, SyntacticInfo)
      val varTbl = LV.Tbl.mkTable (32, SyntacticInfo)
      val expTbl = CPS.Tbl.mkTable (32, SyntacticInfo)
      val grpTbl = Group.Tbl.mkTable (32, SyntacticInfo)
      val grps = ref ([]: Group.t list)
      (* add a group to the traversal's group list *)
      fun prependGrp group = grps := group :: !grps

      (* record a variable binding *)
      fun newVar currF (var, ty) =
        LV.Tbl.insert varTbl
          (var, { ty=ty, def=currF, uses=CPS.Set.empty, knownfun=NONE })

      (* record a function binding *)
      fun newVarF currF (f as (kind, name, _, tys, _)) =
        let val ty = kindToCty (kind, tys)
        in  LV.Tbl.insert varTbl
              (name, { ty=ty, def=currF, uses=CPS.Set.empty, knownfun=SOME f })
        end

      (* record a variable use at this expression *)
      fun useVar exp (CPS.VAR var) =
            let val { ty, def, uses, knownfun } = LV.Tbl.lookup varTbl var
                  handle SyntacticInfo =>
                  (print (LV.lvarName var ^ " missing\n"); raise SyntacticInfo)
                val uses' = CPS.Set.add (uses, exp)
            in  LV.Tbl.insert varTbl (var,
                 { ty=ty, def=def, uses=uses', knownfun=knownfun })
            end
        | useVar _ _ = ()

      (* record a recursive group *)
      fun newGrp (label, bindings, fv, exp) =
        (Group.Tbl.insert grpTbl
           (Group.wrap label,
            { functions=Vector.fromList bindings, fv=fv, exp=exp }))

      (* combine two use intervals *)
      fun mergeLT ((fut1, lut1), (fut2, lut2)) =
        (Int.min (fut1, fut2), Int.max(lut1, lut2))

      (* combine free-variable sets *)
      val union = LV.Set.union
      (* add a variable to the free-variable set *)
      fun add (m, v, depth) = LV.Set.add (m, v)
      (* remove a locally bound variable from the free variables *)
      fun subtract (m, v) = LV.Set.subtract (m, v)
      (* remove locally bound variables from the free variables *)
      fun subtracts (m, xs) = LV.Set.subtractList (m, xs)
      (* add an operand's free variables *)
      fun addV (m, CPS.VAR v, depth) = add (m, v, depth)
        | addV (m, _, _) = m
      (* add the operands' free variables *)
      fun addVs (m, vs, depth) =
        foldl (fn (v, m) => addV (m, v, depth)) m vs

      (* collect information for a nested function and return its free variables *)
      fun walkF
        (parent, label, depth)
        (function as (kind, name, args, tys, body)) =
        let val () = ListPair.appEq (newVar function) (args, tys)
            val fv = subtracts (walkE (function, depth + 1) body, args)
            (*>DEBUG *)
            (* val cnt = LV.Set.foldl (fn (v, cnt) => *)
            (*   case LV.Tbl.find varTbl v *)
            (*     of SOME {ty=CPS.CNTt _, ...} => v :: cnt *)
            (*      | SOME _ => cnt *)
            (*      | NONE => raise Fail (LV.lvarName v ^ "?") *)
            (* ) [] fv *)
            (* val () = app print [ *)
            (*   "CNT ", LV.lvarName name, ": ", Int.toString (length cnt), "[", *)
            (*    String.concatWithMap "," LV.lvarName cnt, "]\n" *)
            (* ] *)
            (*<DEBUG *)
        in  CPS.FunTbl.insert funTbl
              (function, { binder=parent, fv=fv, group=Group.wrap label,
                           depth=depth }: fun_info);
            fv
        end
      (* collect information for a function body *)
      and walkE (currF, depth) =
        let
          val newVar' = newVar currF
          val newVarF' = newVarF currF
          (* record bindings and uses, and return the free variables *)
          fun exp e =
            (CPS.Tbl.insert expTbl (e, { enclosing=currF });
             case e
               of CPS.FIX (bindings, cexp) =>
                    let val label = CPS.labelOf e
                        val names = map #2 bindings
                        val () = app newVarF' bindings
                        val () = prependGrp (Group.wrap label)
                        val fvs = map (walkF (currF, label, depth)) bindings
                        val fv = foldr union LV.Set.empty fvs
                        val () =
                          newGrp (label, bindings, subtracts (fv, names), e)
                        val fv' = exp cexp
                    in  subtracts (union (fv', fv), names)
                    end
                | CPS.APP (_, f, args) =>
                    (app (useVar e) (f :: args);
                     addVs (LV.Set.empty, f :: args, depth))
                     (* LV.Set.fromList (f :: args)) *)
                | CPS.RECORD (_, values, v, cexp) =>
                    let val used = map #1 values
                    in  newVar' (v, CPS.rPtrTy (List.length values));
                        app (useVar e) used;
                        addVs (subtract (exp cexp, v), used, depth)
                    end
                | CPS.SELECT (_, arg, x, ty, cexp) =>
                    (useVar e arg; newVar' (x, ty);
                     addV (subtract (exp cexp, x), arg, depth))
                | CPS.OFFSET _ => raise Fail "offset"
                | CPS.SWITCH (value, _, branches) =>
                    let val fvs = map exp branches
                        val fv  = foldl union LV.Set.empty fvs
                    in  useVar e value; addV (fv, value, depth)
                    end
                | CPS.BRANCH (_, args, _, expT, expF) =>
                    let val fv = union (exp expT, exp expF)
                    in  app (useVar e) args; addVs (fv, args, depth)
                    end
                | CPS.SETTER (_, args, _, cexp) =>
                    (app (useVar e) args; addVs (exp cexp, args, depth))
                | (CPS.LOOKER (_, values, x, ty, cexp) |
                   CPS.ARITH  (_, values, x, ty, cexp) |
                   CPS.PURE   (_, values, x, ty, cexp)) =>
                    (app (useVar e) values; newVar' (x, ty);
                     addVs (subtract (exp cexp, x), values, depth))
                | CPS.RCC (_, _, _, args, returns, cexp) =>
                    (app (useVar e) args; app newVar' returns;
                     addVs (subtracts (exp cexp, map #1 returns), args, depth)))
        in
          exp
        end
      val (_, _, args, tys, body) = cps
    in
      ListPair.appEq (newVar cps) (args, tys);
      walkE (cps, 1) body;
      T {
        funTbl=funTbl,
        varTbl=varTbl,
        expTbl=expTbl,
        grpTbl=grpTbl,
        functions=Vector.fromList (map #1 (CPS.FunTbl.listItemsi funTbl)),
        groups=Vector.fromList (List.rev (!grps)),
        lam0=cps
      }
    end

  fun typeof (T { varTbl, lam0, ... }) v =
    if LV.same (#2 lam0, v) then
      CPS.FUNt
    else
      #ty (LV.Tbl.lookup varTbl v)
      handle e => (print (LV.lvarName v ^ " is not a source variable\n"); raise e)

  fun enclosing (T { expTbl, ... }) e =
    #enclosing (CPS.Tbl.lookup expTbl e)
    handle SyntacticInfo => (print "missing expression\n";
                             raise SyntacticInfo)

  fun enclosingUser (T { expTbl, funTbl, ...}) e =
    let (* find the nearest user function *)
        fun walkUp (f as ((CPS.CONT | CPS.KNOWN_CONT), _, _, _, _)) =
              let val binder = #binder (CPS.FunTbl.lookup funTbl f)
              in  walkUp binder
              end
          | walkUp f = f
    in  walkUp (#enclosing (CPS.Tbl.lookup expTbl e))
    end

  fun returnCont t e =
    let val (_, _, args, tys, _) = enclosingUser t e
    in  case (args, tys)
          of (x::xs, CPS.CNTt _::ts) => SOME x
           | _ => NONE
    end

  (* collect the enclosing functions of a set of use expressions *)
  fun enclosingFs (t, usePoints) =
    CPS.Set.foldl (fn (p, set) => CPS.FunSet.add (set, enclosing t p))
                   CPS.FunSet.empty
                   usePoints
  fun defSite (T { varTbl, expTbl, lam0, ... }) v =
    if LV.same (#2 lam0, v) then
      lam0
    else
      #def (LV.Tbl.lookup varTbl v)
  fun useSites (t as (T { varTbl, lam0, ... })) v =
    if LV.same (#2 lam0, v) then
      CPS.FunSet.empty
    else
      enclosingFs (t, #uses (LV.Tbl.lookup varTbl v))
      handle SyntacticInfo => (print (LV.lvarName v ^ " missing\n");
                               raise SyntacticInfo)
  fun usePoints (t as (T { varTbl, lam0, ... })) v =
    if LV.same (#2 lam0, v) then
      CPS.Set.empty
    else
      #uses (LV.Tbl.lookup varTbl v)
      handle SyntacticInfo => (print (LV.lvarName v ^ " missing\n");
                               raise SyntacticInfo)

  fun knownFun (t as (T { varTbl, lam0, ... })) v =
    if LV.same (#2 lam0, v) then
      SOME lam0
    else
      (* GROSS HACK *)
      #knownfun (LV.Tbl.lookup varTbl v)
      handle SyntacticInfo => (print (LV.lvarName v ^ " missing\n");
                               raise SyntacticInfo)

  fun isTopLevel (T { lam0, ... }) (f: CPS.function) = LV.same (#2 lam0, #2 f)

  fun binderOf (T { funTbl, lam0, ... }) f =
    if LV.same (#2 lam0, #2 f) then
      NONE
    else
      SOME (#binder (CPS.FunTbl.lookup funTbl f))
  fun userBinderOf (T { funTbl, lam0, ... }) f =
    if LV.same (#2 lam0, #2 f) then
      NONE
    else
      let (* find the nearest user function *)
          fun walkUp (f as ((CPS.CONT | CPS.KNOWN_CONT), _, _, _, _)) =
                let val binder = #binder (CPS.FunTbl.lookup funTbl f)
                in  walkUp binder
                end
            | walkUp f = f
      in  SOME (walkUp (#binder (CPS.FunTbl.lookup funTbl f)))
      end
  fun fv (T { funTbl, lam0, ... }) f =
    if LV.same (#2 lam0, #2 f) then
      LV.Set.empty
    else
      #fv (CPS.FunTbl.lookup funTbl f)
  fun groupOf (T { funTbl, lam0, ... }) f =
    if LV.same (#2 lam0, #2 f) then
      raise Fail "looking up group of the top level lambda"
    else
      #group (CPS.FunTbl.lookup funTbl f)
  fun depthOf (T { funTbl, lam0, ... }) f =
    if LV.same (#2 lam0, #2 f) then
      0
    else
      #depth (CPS.FunTbl.lookup funTbl f)

  fun groupOfExp (T _) (exp as CPS.FIX _) = Group.fromExp exp
    | groupOfExp (T _) _ = raise Fail "groupOfExp: not a fix"
  fun groupFV (T { grpTbl, ... }) g = #fv (Group.Tbl.lookup grpTbl g)
  fun groupFun (T { grpTbl, ... }) g = #functions (Group.Tbl.lookup grpTbl g)
  fun groupExp (T { grpTbl, ... }) g = #exp (Group.Tbl.lookup grpTbl g)
  fun isContGroup (T { grpTbl, ... }) g =
    case #functions (Group.Tbl.lookup grpTbl g)
      of #[((CPS.CONT | CPS.KNOWN_CONT), _, _, _, _)] => true
       | _ => false

  fun appF (T { funTbl, ... }) f =
    CPS.FunTbl.appi (fn (function, _) => f function) funTbl
  fun appV (T { varTbl, ... }) f = LV.Tbl.appi (fn (v, _) => f v) varTbl
  fun foldF (T { funTbl, ... }) f zero =
    CPS.FunTbl.foldi (fn (function, _, acc) => f (function, acc)) zero funTbl
  fun foldV (T { varTbl, ... }) f zero =
    LV.Tbl.foldi (fn (v, _, acc) => f (v, acc)) zero varTbl
  fun foldApp (T { expTbl, ... }) f zero =
    CPS.Tbl.foldi
      (fn (CPS.APP app, _, acc) => f (app, acc)
        | (_, _, acc) => acc) zero expTbl
  fun appApp (T { expTbl, ... }) f =
    CPS.Tbl.appi
      (fn (CPS.APP app, _) => f app
        | _ => ()) expTbl
  fun foldExp (T { expTbl, ... }) f zero =
    CPS.Tbl.foldi (fn (exp, _, acc) => f (exp, acc)) zero expTbl
  fun appExp (T { expTbl, ... }) f =
    CPS.Tbl.appi (fn (exp, _) => f exp) expTbl

  fun functions (T { functions, ... }) = functions
  fun groups (T { groups, ... }) = groups
  fun numVars (T { varTbl, ... }) = LV.Tbl.numItems varTbl
  fun numFuns (T { funTbl, ... }) = CPS.FunTbl.numItems funTbl
  fun topLevel (T { lam0, ... }) = lam0

  fun dump (t as (T { funTbl, varTbl, ... })) =
    let val p = print
        (* format a diagnostic list *)
        fun lst xs = "[" ^ String.concatWith ", " xs ^ "]"
        (* get a function's name for diagnostics *)
        val funName = LV.lvarName o (#2: CPS.function -> CPS.lvar)
        (* print a function's information *)
        fun pF (function: CPS.function, { binder, fv, group, depth }) =
          (p (concat ["fun ", funName function,
                      " of group ", Group.toString group,
                      " at depth ", Int.toString depth, ": "]);
           p ("inside " ^ funName binder);
           p "; ";
           p ("fv: " ^ lst (map LV.lvarName (LV.Set.toList fv)));
           p "\n")
        (* print a variable's information *)
        fun pV (var, { ty, def, uses, knownfun }) =
          (p ("var " ^ LV.lvarName var ^ CPSUtil.ctyToString ty ^ ": ");
           (case knownfun
              of NONE => ()
               | SOME _ => p ("is known fun"));
           p ("defined in " ^ funName def ^ "; ");
           p ("used in " ^
              lst (map funName (CPS.FunSet.listItems (enclosingFs (t, uses)))));
           p "\n")
    in  p "=========== Syntactic Info =============\n";
        CPS.FunTbl.appi pF funTbl;
        LV.Tbl.appi pV varTbl;
        p "========================================\n"
    end
end

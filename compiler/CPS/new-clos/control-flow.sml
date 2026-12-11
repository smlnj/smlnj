(* control-flow.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Derive a control-flow graph from the flow analysis.
 *
 * This module provides two many functionalities:
 *   1. It groups user functions connected by known calls into clusters.
 *      In this phase, continuations are considered a part of the enclosing
 *      user function.
 *   2. Each cluster is converted into control-flow graphs, whose definitions
 *      are shown below.
 * Free analysis uses this graph to estimate capture lifetimes, and calling
 * convention selection uses it to estimate register pressure across calls.
 *)

signature CONTROL_FLOW = sig
  type prob = real
    (* estimated branch probability *)
  type label = CPS.label
  type cluster
    (* user functions connected by known calls; this is opaque here since the
     * external module shouldn't use this directly. *)

  datatype graph = Graph of {
    roots: function list,
      (* cluster entries *)
    nodes: function list,
      (* internal functions, which have no external call sites *)
    fmap: function CPS.FunMap.map,
      (* user-function nodes indexed by their CPS bindings *)
    kmap: cont CPS.FunMap.map
      (* continuations indexed by their CPS bindings *)
  }

  (* A user function and its stages graph. A function is broken down into
   * "stages" (see free-analysis.sml), which are a block of code without
   * branches or function calls. *)
  and function = Function of {
    cps: CPS.function,
      (* the original CPS binding *)
    isClusterEntry: bool,
      (* whether this function is a root of its cluster *)
    sccnum: int,
      (* component in the known-call graph *)
    entry: stage,
      (* entry stage *)
    stages: stage list,
      (* depth-first order, excluding the entry stage *)
    callers: stage list ref
      (* stages with a known call to this function *)
  }

  (* A continuation and its entry stage (the rest of the stages are reachable
   * from the entry) *)
  and cont = Cont of {
    cps: CPS.function,
      (* the original CPS binding *)
    stage: stage
      (* stage entered when the continuation is invoked *)
  }

  (* A straight-line region ending at a call or branch *)
  and stage = Stage of {
    succs: successor,
      (* control transfer ending this stage *)
    succlbl: CPS.label,
      (* label of the call or branch ending this stage *)
    preds: stage list ref,
      (* stages with an edge to this stage *)
    function: function option ref,
      (* enclosing function, filled while connecting the graph *)
    exp: CPS.cexp,
      (* expression starting this stage *)
    recursive: bool,
      (* whether this stage is on the recursive path *)
    fixes: CPS.function list list,
      (* FIX groups encountered in this stage, in source order *)
    (** separate sets for general-purpose (GP) and floating-point (FP) values *)
    defGP: LambdaVar.Set.set,
      (* general-purpose variables defined in this stage *)
    defFP: LambdaVar.Set.set,
      (* floating-point variables defined in this stage *)
    useGP: LambdaVar.Set.set,
      (* general-purpose variables used in this stage *)
    useFP: LambdaVar.Set.set,
      (* floating-point variables used in this stage *)
    liveInGP: LambdaVar.Set.set,
      (* general-purpose variables free at stage entry *)
    liveInFP: LambdaVar.Set.set,
      (* floating-point variables free at stage entry *)
    maxLiveGP: int,
      (* peak number of live general-purpose variables *)
    maxLiveFP: int
      (* peak number of live floating-point variables *)
  }

  and successor
    = Return
        (* invoke a continuation that is not locally bound *)
    | TailCall of callee
        (* call without a return *)
    | Call     of callee * cont
        (* call and resume at a locally bound continuation *)
    | Raise    of cont (* always the dummy cont *)
        (* invoke an exception handler *)
    | Join     of cont
        (* jump to a locally bound continuation *)
    | Branch   of (stage * prob) list
        (* successor stages with estimated branch probabilities *)
  and callee
    = Direct of CPS.function
        (* exactly one callee is known from the flow analysis *)
    | Known  of CPS.function list
        (* a complete set of possible callees *)
    | Escape
        (* the analysis does not give a complete callee set *)

  val cluster : SyntacticInfo.t * Web.ctx -> cluster list
    (* group user functions connected by known calls *)
  val convert : cluster list * SyntacticInfo.t * Web.ctx -> graph list
    (* build the stage graphs for the clusters *)

  structure SMap : ORD_MAP where type Key.ord_key = stage
  structure SSet : ORD_SET where type Key.ord_key = stage
  structure STbl : MONO_HASH_TABLE where type Key.hash_key = stage

  structure GMap : ORD_MAP where type Key.ord_key = graph
  structure GSet : ORD_SET where type Key.ord_key = graph
  structure GTbl : MONO_HASH_TABLE where type Key.hash_key = graph

  val toStringC : cluster -> string
    (* format a cluster *)
  val toStringG : graph -> string
    (* format a graph *)
  val toStringF : function -> string
    (* format a function and its stages *)
  val toStringS : stage -> string
    (* format a stage *)
  val toStringSucc : successor -> string
    (* format a control transfer *)
  val toStringCallee : callee -> string
    (* format the possible callees *)
end

local

fun impossible message =
  ClosureUtil.impossible ("control-flow", message)

(* shorthands *)
structure LV   = LambdaVar
structure S    = SyntacticInfo
structure W    = Web
structure WC   = WebConvention
structure CGoptions = Control.CG

(* synonyms *)
type prob = real
type label = CPS.label

fun probToString (prob: prob): string =
  concat [Real.fmt (StringCvt.FIX (SOME 1)) (prob * 100.0), "%"]

fun notP (p: prob): prob = 1.0 - p

val LOG = ClosureUtil.DEBUG

(* The concrete representation of a cluster *)
datatype cluster = Cluster of {
  entries: (CPS.function * CPS.function list) list,
    (* a list of entry function and their successors *)
  internals: (CPS.function * CPS.function list) list
    (* a list of internal function and its successors *)
}

(* Find the return continuation from a function call *)
fun findCNT (syn, f, args) =
  let fun findInArgs [] = NONE
        | findInArgs (CPS.VAR k :: args) =
            (case S.typeof syn k
               of CPS.CNTt _ => SOME k
                | _ => NONE)
        | findInArgs (_ :: _) = NONE
      fun isCNTt (CPS.CNTt _) = true
        | isCNTt _ = false
      fun findFree f =
        case S.knownFun syn f
          of SOME f =>
               let val fv = S.fv syn f
                   val kfv =
                     LV.Set.filter (fn v => isCNTt (S.typeof syn v)) fv
               in  case LV.Set.toList kfv
                     of [] => NONE
                      | ks => SOME (List.last ks)
                          (* GROSS HACK: the only situation when a
                           * function may close over more than one
                           * continuation is when it closes over the
                           * bogus continuation passed to exception
                           * handlers. Since that continuation is always
                           * generated first, we use the name to figure
                           * out what is generated last. *)
               end
          | NONE => NONE
  in  case findInArgs args
        of NONE => NONE (* CONSIDER: findFree f *)
         | SOME k => SOME k
  end

(* Find connected components in the control-flow graph *)
structure Cluster :> sig
  val cluster: S.t * Web.ctx -> cluster list
  val check: cluster -> unit
  val toString: cluster -> string
  val toString': cluster -> string
end = struct

  fun cluster (syn, web) =
    let val funtbl : CPS.function list URef.uref CPS.FunTbl.hash_table =
          CPS.FunTbl.mkTable (S.numFuns syn,
            impossible "cluster: missing function entry")
        val calleetbl: CPS.function list CPS.FunTbl.hash_table =
          CPS.FunTbl.mkTable (S.numFuns syn,
            impossible "cluster: missing function entry")
        fun union (x, y) =
          if URef.equal (x, y)
            then ()
            else ignore (URef.unify (op@) (x, y))
        val topF = S.topLevel syn
        fun forallF f = (f topF; S.appF syn f)
        val () = forallF (fn f =>
          case #1 f
            of (CPS.CONT | CPS.KNOWN_CONT) => ()
             | _ => CPS.FunTbl.insert funtbl (f, URef.uRef [f])
        )
        fun lookup f =
          case CPS.FunTbl.find funtbl f
            of SOME x => x
             | NONE => raise impossible
                 ("cluster: missing user function " ^ LV.lvarName (#2 f))
        (* Follow local continuations as part of the caller's body
         * their calls contribute to the same user-function node, whereas
         * nested user functions are scanned separately.
         *)
        fun scan ((CPS.CONT | CPS.KNOWN_CONT), _, _, _, _) = ()
          | scan (f as (_, _, _, _, body)) =
          let val fcell = lookup f
              (* a join may be reached along several paths; scan it once *)
              fun conts (f as (_, _, _, _, body), (visited, rest)) =
                    if CPS.FunSet.member (visited, f) then
                      (visited, rest)
                    else
                      calls (body, (CPS.FunSet.add (visited, f), rest))
              and calls (exp as CPS.APP (label, CPS.VAR g, args), (visited, rest)) =
                   let val (visited, rest) =
                         case (S.typeof syn g, W.callee (web, g))
                           of (CPS.CNTt _, _) =>
                                (case S.knownFun syn g
                                   of SOME (join as ((CPS.KNOWN_CONT|CPS.CONT), _, _, _, _)) =>
                                        (* join points *)
                                        conts (join, (visited, rest))
                                    | _ => (visited, rest))
                            | (_, NONE) => (visited, rest)
                            | (_, SOME callees) =>
                                (app (fn g => union (fcell, lookup g)) callees;
                                 (visited, callees @ rest))
                   in  case findCNT (syn, f, args)
                        of NONE => (* known tail call *) (visited, rest)
                         | SOME k =>
                             case S.knownFun syn k
                               of SOME cont => conts (cont, (visited, rest))
                                | NONE => (* tail call *) (visited, rest)
                   end
                | calls (CPS.APP _, (visited, rest)) = (visited, rest)
                | calls ((CPS.RECORD (_, _, _, e)
                         |CPS.SELECT (_, _, _, _, e)
                         |CPS.OFFSET (_, _, _, e)
                         |CPS.SETTER (_, _, _, e)
                         |CPS.LOOKER (_, _, _, _, e)
                         |CPS.ARITH  (_, _, _, _, e)
                         |CPS.PURE   (_, _, _, _, e)
                         |CPS.RCC    (_, _, _, _, _, e)), (visited, rest)) =
                    calls (e, (visited, rest))
                | calls (CPS.BRANCH (_, _, _, e1, e2), (visited, rest)) =
                    calls (e2, calls (e1, (visited, rest)))
                | calls (CPS.SWITCH (_, _, es), (visited, rest)) =
                    foldr calls (visited, rest) es
                | calls (CPS.FIX (_, e), (visited, rest)) =
                    let fun scanK (
                              ((CPS.CONT | CPS.KNOWN_CONT), _, _, _, e),
                              rest
                            ) =
                              calls (e, rest)
                          | scanK (_, rest) = rest
                    (* in  foldr scanK (calls (e, rest)) gs *)
                    in  calls (e, (visited, rest))
                    end
              val (_, callees) = calls (body, (CPS.FunSet.empty, []))
          in  CPS.FunTbl.insert calleetbl (f, callees)
          end
        val () = forallF scan

        (* A boxed or escaped function can be entered through a stored value,
         * so it remains a root even when there are known callers in the cluster
         *)
        fun partFunctions ([], top, entries, internals) =
              (top, rev entries, rev internals)
          | partFunctions (f :: rest, top, entries, internals) =
              if S.isTopLevel syn f then
                partFunctions (rest, f :: top, entries, internals)
              else if W.isClean (W.webOfFun (web, f)) then
                partFunctions (rest, top, entries, f :: internals)
              else
                partFunctions (rest, top, f :: entries, internals)
        fun convert functions =
          let val (top, entries, internals) =
                partFunctions (functions, [], [], [])
              fun addCL f = (f, CPS.FunTbl.lookup calleetbl f)
          in  Cluster {
                entries=map addCL (top @ entries),
                internals=map addCL internals
              }
          end
        fun extract (cell, clusters: cluster list) =
          case URef.!! cell
            of [] => (* Already collected *) clusters
             | functions => (
                 URef.update (cell, []);
                 convert functions :: clusters
               )
    in  rev (
          CPS.FunTbl.fold
            extract
            (extract (CPS.FunTbl.lookup funtbl topF, []))
            funtbl
        )
    end

  fun toString (Cluster { entries, internals }): string =
    concat ["Cluster {\n",
      " entries=[",
      String.concatWithMap ", " (LV.lvarName o #2 o #1) entries, "],\n",
      " internals=[",
      String.concatWithMap ", " (LV.lvarName o #2 o #1) internals, "]\n",
      "}"
    ]

  fun edgeToString (f: CPS.function, succs: CPS.function list) = concat [
    LV.lvarName (#2 f), "->{",
      String.concatWithMap "," (LV.lvarName o #2) succs,
    "}"
  ]

  fun toString' (Cluster { entries, internals }): string =
    concat ["Cluster {\n",
      " entries=[",
      String.concatWithMap ", " edgeToString entries, "],\n",
      " internals=[",
      String.concatWithMap ", " edgeToString internals, "]\n",
      "}"
    ]

  fun check (cl as Cluster {entries, internals}) = LOG (fn out =>
    let val all = entries @ internals
        fun find (f: CPS.function) =
          case List.find (fn (g', _) => LV.same (#2 f, #2 g')) all
            of NONE => (
                 TextIO.output (out,
                   "Error: function " ^ LV.lvarName (#2 f)
                   ^ " is not in the cluster\n");
                 TextIO.output (out, toString' cl);
                 TextIO.output (out, "\n");
                 raise impossible "check: callee is missing from cluster")
             | SOME edge => edge

        fun dfs ([], seen) = seen
          | dfs ((f, fs)::todo, seen) =
              if CPS.FunSet.member (seen, f) then
                dfs (todo, seen)
              else
                dfs (map find fs @ todo, CPS.FunSet.add (seen, f))
        val seen = dfs (entries, CPS.FunSet.empty)
    in  case entries
          of [] => (
               TextIO.output (out, "Warning: unreachable cluster:\n");
               TextIO.output (out, toString' cl);
               TextIO.output (out, "\n");
               ()
             )
           | _ => app (fn (f, _) =>
               if not (CPS.FunSet.member (seen, f)) then
                 (TextIO.output (out,
                    "Warning: function " ^ LV.lvarName (#2 f)
                    ^ " is not reachable from roots\n");
                  TextIO.output (out, toString' cl);
                  TextIO.output (out, "\n"))
                  (* raise Fail "check: callee is missing from cluster") *)
               else ()
             ) all
    end)
end

(* representation of a graph *)
datatype graph = Graph of {
  roots: function list,
    (* cluster entries *)
  nodes: function list,
    (* internal functions, excluding the roots *)
  fmap: function CPS.FunMap.map,
  kmap: cont CPS.FunMap.map
}
and function = Function of {
  cps: CPS.function,
  isClusterEntry: bool,
  sccnum: int,
    (* component in the known-call graph *)
  entry: stage,
  stages: stage list,
    (* traversal order, excluding the entry stage *)
  callers: stage list ref
    (* stages with a known call to this function *)
}
and cont = Cont of {
  cps: CPS.function,
  stage: stage
}
and stage = Stage of {
  succs: successor,
  succlbl: CPS.label,
  preds: stage list ref,
  function: function option ref,
  exp: CPS.cexp,
  recursive: bool,
  fixes: CPS.function list list,
  defGP: LV.Set.set,
  defFP: LV.Set.set,
  useGP: LV.Set.set,
  useFP: LV.Set.set,
  liveInGP: LV.Set.set,
  liveInFP: LV.Set.set,
  maxLiveGP: int,
  maxLiveFP: int
}
and successor
  = Return
  | TailCall of callee
  | Call     of callee * cont
  | Raise    of cont (* dummy cont *)
  | Join     of cont
  | Branch   of (stage * prob) list
and callee
  = Direct of CPS.function
  | Known  of CPS.function list
  | Escape

datatype obj = Handler | Kont of cont | Func of function

(* Helper functions for the graph *)
structure Graph = struct
  fun stamp (Stage { exp, ... }): CPS.label = CPS.labelOf exp

  (* Successor stages within the current function *)
  fun succStages Return = []
    | succStages (TailCall _) = []
    | succStages (Call (_, Cont {stage, ...})) = [(stage, 1.0)]
    | succStages (Join (Cont {stage, ...})) = [(stage, 1.0)]
    | succStages (Raise _) = []
    | succStages (Branch brs) = brs

  fun succs (Stage {succs, ...}) = succStages succs
  fun isRecursive (Stage {recursive, ...}) = recursive

  fun updatePred (src, dsts) =
    app (fn Stage {preds, ...} => preds := src :: !preds) dsts

  fun updateCaller (caller: stage, callees: function list) =
    app (fn Function {callers, ...} => callers := caller :: !callers) callees


  fun toStringF (Function {
    cps, sccnum, isClusterEntry, entry, stages, callers=ref callers
  }): string =
    concat [
      if isClusterEntry then "entry " else "",
      "func ", LV.lvarName (#2 cps),
       "(", Int.toString sccnum, ") {        # callers:",
      String.concatWithMap "," (LV.lvarName o stamp) callers, "\n",
      "==entry==\n",
      toStringS entry, "\n",
      "==-----==\n",
      String.concatWithMap "\n" toStringS stages,
      "}\n"
    ]
  and toStringG (Graph { roots, nodes, ... }): string =
    String.concatWithMap "\n\n" toStringF (roots @ nodes)
  and toStringS (s as Stage {
    exp, function,
    succs, succlbl, preds, recursive, fixes,
    defGP, defFP, useGP, useFP, liveInGP, liveInFP, maxLiveGP, maxLiveFP
  }): string =
    concat [
      LV.lvarName (stamp s), ":        # preds: ",
      String.concatWithMap "," (LV.lvarName o stamp) (!preds), "\n",
      "  # recursive: {", if recursive then "true" else "false", "}\n",
      "  # defGP: {", toStringLVS defGP, "}\n",
      "  # defFP: {", toStringLVS defFP, "}\n",
      "  # useGP: {", toStringLVS useGP, "}\n",
      "  # useFP: {", toStringLVS useFP, "}\n",
      "  # liveInGP: {", toStringLVS liveInGP, "}\n",
      "  # liveInFP: {", toStringLVS liveInFP, "}\n",
      "  # fixes: {",
           String.concatWithMap "," (LV.lvarName o #2) (List.concat fixes),
          "}\n",
      "  # maxLiveGP: {", Int.toString maxLiveGP, "}\n",
      "  # maxLiveFP: {", Int.toString maxLiveFP, "}\n",
      PPCps.cexpToString exp, "\n",
      "  ...\n",
      "  ", toStringSucc succs, "\n"
    ]
  and toStringLVS set = String.concatWithMap "," LV.lvarName (LV.Set.toList set)
  and toStringSucc Return = "return"
    | toStringSucc (TailCall callee) = "tail " ^ toStringCallee callee
    | toStringSucc (Join (Cont {cps, stage})) =
        "join " ^ LV.lvarName (stamp stage)
    | toStringSucc (Call (callee, Cont {cps, stage})) = concat [
        "call ", toStringCallee callee, " return to ", LV.lvarName (stamp stage)
      ]
    | toStringSucc (Raise (Cont {cps, stage})) =
        "raise (" ^ LV.lvarName (stamp stage) ^ ")"
    | toStringSucc (Branch brs) = concat [
        "br ", String.concatWithMap " " (fn (stage, prob) =>
          concat ["[", LV.lvarName (stamp stage), " ", probToString prob, "]"]
        ) brs
      ]
  and toStringCallee (Direct f) = LV.lvarName (#2 f)
    | toStringCallee (Known fs) = concat [
        "{", String.concatWithMap "," (LV.lvarName o #2) fs, "}"
      ]
    | toStringCallee Escape = "escape"

  fun updateFunction (s as Stage {function, ...}, f as Function { cps, ...}) =
    case !function
      of SOME (Function {cps=cps', ...}) => function := NONE
           (* GROSS HACK: the dummy continuation ``belongs'' to multiple
            * functions *)
           (* ^ " -> " ^ LV.lvarName (#2cps)) *)
       | NONE => function := SOME f

  fun representative (Graph {fmap, ...}) =
    case CPS.FunMap.firsti fmap
      of SOME (f, _) => f
       | NONE => raise impossible "empty graph"

  fun allFixes (Function { entry, stages, ... }) =
    List.concatMap (fn Stage { fixes, ... } => fixes ) (entry :: stages)

  structure GKey : sig include ORD_KEY include HASH_KEY end = struct
    type ord_key = graph
    fun compare (g1, g2) =
      CPS.FunMap.Key.compare (representative g1, representative g2)
    type hash_key = graph
    val hashVal = CPS.FunTbl.Key.hashVal o representative
    fun sameKey (g1, g2) =
      CPS.FunTbl.Key.sameKey (representative g1, representative g2)
  end
  structure GMap = RedBlackMapFn(GKey)
  structure GSet = RedBlackSetFn(GKey)
  structure GTbl = HashTableFn(GKey)

  structure SKey : sig include ORD_KEY include HASH_KEY end = struct
    type ord_key = stage
    fun compare (Stage {exp=e1, ...}, Stage {exp=e2, ...}) =
      CPS.Map.Key.compare (e1, e2)
    type hash_key = stage
    val hashVal = CPS.Tbl.Key.hashVal o (fn Stage {exp, ...} => exp)
    fun sameKey (Stage {exp=e1, ...}, Stage {exp=e2, ...}) =
      CPS.Tbl.Key.sameKey (e1, e2)
  end
  structure SMap = RedBlackMapFn(SKey)
  structure SSet = RedBlackSetFn(SKey)
  structure STbl = HashTableFn(SKey)
end

(* Wu-Larus branch-prediction heuristics *)
structure BranchPredict :> sig
  val predict : CPS.P.branch * CPS.value list * stage * stage -> prob option
end = struct
  structure P = CPS.P
  (* Constants *)
  val never   : prob = 0.0
  val always  : prob = 1.0
  val unlikely: prob = 0.01
  val likely  : prob = 0.99

  (* Wu-Larus heuristics
   * CONSIDER:
   * https://github.com/llvm/llvm-project/blob/main/llvm/lib/Analysis/BranchProbabilityInfo.cpp
   * *)
  val PH  = 0.80   val notPH  = notP PH
  val OH  = 0.84   val notOH  = notP OH
  val RH  = 0.72   val notRH  = notP RH
  val LEH = 0.80   val notLEH = notP LEH

  (* Combine a conditional branch probability (trueP) with a prediction
   * heuristic (takenP) using Dempster-Shafer theory.
   * The equations (Wu-Larus 1994) are:
   *   t = trueP * takenP / d
   *   f = ((1 - trueP) * (1 - takenP)) / d
   * where
   *   d = trueP * takenP + (1 - trueP) * (1 - takenP)
   *)
  fun combineProb {trueP: prob, takenP: prob}: {t: prob, f: prob} =
    let val d = trueP * takenP + (1.0 - trueP) * (1.0 - takenP)
        val t = trueP * takenP / d
        val f = ((1.0 - trueP) * (1.0 - takenP)) / d
    in  {t = t, f = f}
    end

  fun predict (test, args, stage1, stage2) : prob option =
    let fun combine (f, prob) =
          (case (f (), prob)
             of (NONE, NONE) => NONE
              | (NONE, p as SOME _) => p
              | (p as SOME _, NONE) => p
              | (SOME takenP, SOME trueP) =>
                  let val prob = combineProb {trueP=trueP, takenP=takenP}
                  in  SOME (#t prob)
                  end)
        val Stage {succs=succ1, recursive=rec1, ...} = stage1
        val Stage {succs=succ2, recursive=rec2, ...} = stage2

        (* Pointer heuristic (PH): Predict that a comparison of a pointer
         * against null or of two pointers will fail *)
        fun ph () =
          (case test
             of P.BOXED => SOME PH
              | P.UNBOXED => SOME notPH
              | P.PEQL => SOME notPH
              | P.PNEQ => SOME PH
              | _ => NONE)

        (* Opcode heuristic (OH): Predict that a comparison of an integer for
         * less than zero, less than or equal to zero, or equal to a constant
         * will fail. In SML, floats and strings behave sort of like an
         * integer, so I apply this heuristics to those as well. *)
        fun oh () =
          let datatype num = Zero | Constant | Register
              fun number (CPS.NUM {ival=0, ...}) = Zero
                | number (CPS.NUM _) = Constant
                | number (CPS.REAL {rval, ...}) =
                    if RealLit.isZero rval then Zero else Constant
                | number _ = Register
          in  case (test, args)
                of (P.CMP {oper, ...}, [v1, v2]) =>
                     (case (oper, number v1, number v2)
                        of (P.LT, _, Zero) => SOME notOH
                         | (P.LTE, _, Zero) => SOME notOH
                         | (P.EQL, _, Constant) => SOME notOH

                         | (P.LT, Zero, _) => SOME OH
                         | (P.LTE, Zero, _) => SOME OH
                         | (P.EQL, Constant, _) => SOME notOH

                         | (P.GT, _, Zero) => SOME OH
                         | (P.GTE, _, Zero) => SOME OH
                         | (P.NEQ, _, Constant) => SOME OH

                         | (P.GT, Zero, _) => SOME notOH
                         | (P.GTE, Zero, _) => SOME notOH
                         | (P.NEQ, Constant, _) => SOME OH

                         (* NOTE: = ZERO is not matched because boolean
                          * conditions are lowered to testing against 0. *)

                         | _ => NONE)
                 | (P.FCMP {oper, ...}, [v1, v2]) =>
                     (case (oper, number v1, number v2)
                        of ((P.F_LT | P.F_ULT), _, Zero) => SOME notOH
                         | ((P.F_LE | P.F_ULE), _, Zero) => SOME notOH
                         | ((P.F_EQ | P.F_UE), _, (Zero|Constant)) => SOME notOH

                         | ((P.F_LT | P.F_ULT), Zero, _) => SOME OH
                         | ((P.F_LE | P.F_ULE), Zero, _) => SOME OH
                         | ((P.F_EQ | P.F_UE), (Zero|Constant), _) => SOME notOH

                         | ((P.F_GT | P.F_UGT), _, Zero) => SOME OH
                         | ((P.F_GE | P.F_UGE), _, Zero) => SOME OH
                         | ((P.F_LG | P.F_ULG), _, (Zero|Constant)) => SOME OH

                         | ((P.F_GT | P.F_UGT), Zero, _) => SOME notOH
                         | ((P.F_GE | P.F_UGE), Zero, _) => SOME notOH
                         | ((P.F_LG | P.F_ULG), (Zero|Constant), _) => SOME OH
                         | _ => NONE)
                 | (P.STREQL _, _) => SOME notOH
                 | _ => NONE
          end

        (* NOTE: If one of the branches is itself a branch, these heuristics
         * will not apply. Maybe we can add a ``characteristics'' property to
         * a Branch that states what this branch will likely do to return *)

        (* Return heuristic (RH): Predict a successor that contains a return
         * will not be taken *)
        fun rh () =
          (case (succ1, succ2)
             of (Return, Return) => NONE
              | (Return, (TailCall _ | Call _)) => SOME notRH
              | ((TailCall _ | Call _), Return) => SOME RH
              | _ => NONE)

        (* Loop exit heuristic (LEH): Predict a successor that is a loop exit
         * will not be taken. *)
        fun leh () =
          (case (rec1, rec2)
             of ((true, true) | (false, false)) => NONE
              | (true, false) => SOME LEH
              | (false, true) => SOME notLEH)

        (* Predict that if a branch that throws exception will not be taken *)
        fun raiseExn () =
          (case (succ1, succ2)
             of (Raise _, _) => SOME unlikely
              | (_, Raise _) => SOME likely
              | _ => NONE)

        val heuristics = [ph, oh, rh, leh, raiseExn]
    in  foldl combine NONE heuristics
    end
end (* structure BranchPredict *)

structure Convert :> sig
  val convert : cluster list * S.t * W.ctx -> graph list
end = struct
  structure SCC = GraphSCCFn(CPS.FunMap.Key)

  fun isFloatTy (CPS.FLTt _) = true
    | isFloatTy _ = false

  fun isUntaggedIntTy (CPS.NUMt { tag, ... }) = not tag
    | isUntaggedIntTy _ = false

  fun varOf (CPS.VAR var) = var
    | varOf _ = raise impossible "not a var"

  fun mkGraph (Cluster {entries, internals}) =
    let val map = List.foldl (fn ((f, succs), map) =>
            CPS.FunMap.insert (map, f, succs)
          ) CPS.FunMap.empty (entries @ internals)
        val roots = List.map #1 entries
        fun follow f = CPS.FunMap.lookup (map, f)
    in  {roots=roots, follow=follow}
    end

  fun sccTbl (components: SCC.component list): CPS.function -> int =
    let val tbl =
          CPS.FunTbl.mkTable (32, impossible "getSCC: missing function")
        val insert = CPS.FunTbl.insert tbl
        fun assign (i, []) = ()
          | assign (i, SCC.SIMPLE f :: rest) =
              (insert (f, i); assign (i + 1, rest))
          | assign (i, SCC.RECURSIVE fs :: rest) =
              (app (fn f => insert (f, i)) fs; assign (i + 1, rest))
    in  assign (0, components);
        (fn f => case CPS.FunTbl.find tbl f of SOME i => i | NONE => ~1)
        (* GROSS HACK: the dummy cont is not in the scc table *)
         (* raise Fail (LV.lvarName (#2 f) ^ " not in scc tbl")) *)
    end

  val emptyset = LV.Set.empty

  type vdata = {
    defGP: LV.Set.set, defFP: LV.Set.set,
    useGP: LV.Set.set, useFP: LV.Set.set,
    liveInGP: LV.Set.set, liveInFP: LV.Set.set,
    fixes: CPS.function list list,
    maxLiveGP: int, maxLiveFP: int
  }

  fun defvar (
    v: CPS.lvar, ty: CPS.cty,
    { defGP, defFP, useGP, useFP, liveInGP, liveInFP, fixes, maxLiveGP, maxLiveFP }
    : vdata
  ): vdata =
    let val (defGP, defFP, liveInGP, liveInFP) =
          if isFloatTy ty then
            (defGP, LV.Set.add (defFP, v),
             liveInGP, LV.Set.subtract (liveInFP, v))
          else
            (LV.Set.add (defGP, v), defFP,
             LV.Set.subtract (liveInGP, v), liveInFP)
    in  {defGP=defGP, defFP=defFP, useGP=useGP, useFP=useFP, liveInGP=liveInGP,
         liveInFP=liveInFP, fixes=fixes, maxLiveGP=maxLiveGP, maxLiveFP=maxLiveFP}
    end

  fun deffix (
    fix: CPS.function list,
    { defGP, defFP, useGP, useFP, liveInGP, liveInFP, fixes, maxLiveGP, maxLiveFP }
    : vdata
  ): vdata =
    let val fixes = fix :: fixes
    in  {defGP=defGP, defFP=defFP, useGP=useGP, useFP=useFP, liveInGP=liveInGP,
         liveInFP=liveInFP, fixes=fixes, maxLiveGP=maxLiveGP, maxLiveFP=maxLiveFP}
    end

  fun usevar (
    v: CPS.lvar, ty: CPS.cty,
    { defGP, defFP, useGP, useFP, liveInGP, liveInFP, fixes, maxLiveGP, maxLiveFP }
    : vdata
  ): vdata =
    let val (useGP, useFP, liveInGP, liveInFP) =
          if isFloatTy ty then
            (useGP, LV.Set.add (useFP, v), liveInGP, LV.Set.add (liveInFP, v))
          else
            (LV.Set.add (useGP, v), useFP, LV.Set.add (liveInGP, v), liveInFP)
    in  {defGP=defGP, defFP=defFP, useGP=useGP, useFP=useFP, liveInGP=liveInGP,
         liveInFP=liveInFP, fixes=fixes, maxLiveGP=maxLiveGP, maxLiveFP=maxLiveFP}
    end

  fun useval syn (CPS.VAR v, data) = usevar (v, S.typeof syn v, data)
    | useval syn (_, data) = data

  fun defvars (vars, data) =
    foldl (fn ((v, ty), d) => defvar (v, ty, d)) data vars

  fun usevals syn (values, data) = foldl (useval syn) data values

  fun updateSz (
    { defGP, defFP, useGP, useFP, liveInGP, liveInFP, fixes, maxLiveGP, maxLiveFP }
    : vdata
  ) =
    let (* NEEDSWORK: How about the free variables of the function? *)
        val maxLiveGP = Int.max (maxLiveGP, LV.Set.numItems liveInGP)
        val maxLiveFP = Int.max (maxLiveFP, LV.Set.numItems liveInFP)
    in  {defGP=defGP, defFP=defFP, useGP=useGP, useFP=useFP, liveInGP=liveInGP,
         liveInFP=liveInFP, fixes=fixes, maxLiveGP=maxLiveGP, maxLiveFP=maxLiveFP}
    end

  (* Process an expression by killing its defs and adding its uses *)
  fun process syn (
    defs: (CPS.lvar * CPS.cty) list,
    uses: CPS.value list,
    data: vdata
  ): vdata =
    let val data = defvars (defs, data)
        val data = usevals syn (uses, data)
        val data = updateSz data
    in  data
    end

  fun findCallee (web, f) =
   case W.callee (web, f)
     of NONE => Escape
      | SOME [] => raise impossible
                     ("findCallee: empty callee set for " ^ LV.lvarName f)
      | SOME [x] => Direct x
      | SOME xs => Known xs

  (* Visit recursive successors first, then prefer more likely branches
   * this supplies an order for consumers of the graph *)
  fun traceStageGraph (entry: stage): stage list =
    let fun sort (stages: (stage * prob) list): stage list =
          let fun score (s, p) =
                 if Graph.isRecursive s then (s, 1.0 + p) else (s, p)
              fun gt ((_, p1: real), (_, p2)) = p1 > p2
              val stages = map score stages
              val stages = ListMergeSort.sort gt stages
          in  rev (map #1 stages)
          end
        fun dfs ([], _, order) = order
          | dfs (stage :: todo, seen, order) =
              if LV.Set.member (seen, Graph.stamp stage) then
                dfs (todo, seen, order)
              else
                let val seen = LV.Set.add (seen, Graph.stamp stage)
                    val succs = sort (Graph.succs stage)
                    (* val () = updatePred (stage, succs) *)
                    (* val postorder = *)
                in  dfs (succs @ todo, seen, stage :: order)
                end
        val postorder = dfs ([entry], LV.Set.empty, [])
    in  List.tl (rev postorder) (* traversal order without the entry *)
    end

  (* Fill the reverse links *)
  fun updateBackRefs (funmap: function CPS.FunMap.map): unit =
    let fun lookup f = CPS.FunMap.lookup (funmap, f)
                       handle e => (
                         LOG (fn out =>
                           TextIO.output (out, (LV.lvarName (#2 f)))); raise e)
        fun dfs ([], f, seen) = ()
          | dfs (stage :: todo, f, seen) =
              if LV.Set.member (seen, Graph.stamp stage) then
                dfs (todo, f, seen)
              else
                let val Stage { succs, ... } = stage
                    val (callees, next) =
                      case succs
                        of TailCall callee => ([callee], [])
                         | Call (callee, Cont { stage, ... }) =>
                             ([callee], [stage])
                         | Join (Cont { stage, ... }) => ([], [stage])
                         | Branch brs => ([], map #1 brs)
                         | (Return | Raise _) => ([], [])
                    fun getfun (Direct f) = [lookup f]
                      | getfun (Known fs) = map lookup fs
                      | getfun Escape = []
                    val callees = List.concatMap getfun callees
                in  Graph.updateFunction (stage, f);
                    Graph.updateCaller (stage, callees);
                    Graph.updatePred (stage, next);
                    dfs (next @ todo, f, LV.Set.add (seen, Graph.stamp stage))
                end
    in  CPS.FunMap.app (fn f as Function {entry, cps, ...} =>
          dfs ([entry], f, LV.Set.empty)
        ) funmap
    end

  fun convertTop (
    getSCC: CPS.function -> int,
    info: obj LV.Tbl.hash_table,
    syn: S.t,
    web: W.ctx,
    isEntry: CPS.function -> bool,
    top: CPS.function
  ): unit =
    let datatype cexp = datatype CPS.cexp
        (* This definition needs work: what does it mean to be recursive in
         * imprecise call graph? *)
        fun isRecursive currSCC (Direct g) = currSCC = getSCC g
          | isRecursive currSCC (Known gs) = List.all (fn g => currSCC = getSCC g) gs
                                     (* QUESTION: should this be `exists`? *)
          | isRecursive _ Escape = false
        fun isRecursive' scc (TailCall callee) = isRecursive scc callee
          | isRecursive' scc (Call (callee, Cont {stage=Stage{recursive, ...}, ...})) =
              isRecursive scc callee orelse recursive
          | isRecursive' scc (Join (Cont {stage=Stage{recursive, ...}, ...})) =
              recursive
          | isRecursive' _ (Return | Raise _ | Branch _) = false
        val addInfo = LV.Tbl.insert info
        val findInfo = LV.Tbl.find info
        val process = process syn
        fun scan scc (APP (app as (label, f, args))): successor * CPS.label * bool * vdata =
              let val f = varOf f
                  (* triage the call *)
                  val succ =
                    case S.typeof syn f
                      of CPS.CNTt _ =>
                           (case findInfo f
                              of SOME (Kont cont) => Join cont
                               | _ => Return)
                       | _ =>
                           case findInfo f
                             of SOME Handler =>
                                  (case findCNT (syn, f, args)
                                     of NONE =>
                                          raise impossible
                                            ("scan: handler call has no "
                                             ^ "continuation")
                                      | SOME k =>
                                          case findInfo k
                                            of SOME (Kont cont) =>
                                                 Raise cont
                                             | _ =>
                                                 raise impossible
                                                   (LV.lvarName k
                                                    ^ " convention"))
                              | _ =>
                                  case findCNT (syn, f, args)
                                    of NONE => TailCall (findCallee (web, f))
                                     | SOME k =>
                                         case findInfo k
                                           of SOME (Kont cont) =>
                                                Call (findCallee (web, f), cont)
                                            | _ =>
                                                TailCall (findCallee (web, f))
                  val recursive = isRecursive' scc succ
                  handle e=>raise e
                  val succStages = map #1 (Graph.succStages succ)
                  handle e=>raise e
                  (* QUESTION: What exactly does recursive mean? *)
                  val (liveInGP, liveInFP, recursive) =
                    foldl (fn (Stage {liveInGP, liveInFP, recursive, ...},
                               (gp, fp, re)) =>
                      (LV.Set.union (liveInGP, gp), LV.Set.union (liveInFP, fp),
                       recursive orelse re)
                    ) (LV.Set.empty, LV.Set.empty, recursive) succStages
                  val initData: vdata = {
                    defGP=emptyset, defFP=emptyset,
                    useGP=emptyset, useFP=emptyset,
                    liveInGP=liveInGP, liveInFP=liveInFP,
                    fixes=[],
                    maxLiveGP=0, maxLiveFP=0
                  }
                  val data = process ([], CPS.VAR f :: args, initData)
              in  (succ, label, recursive, data)
              end
          | scan scc (exp as FIX (functions, e)) =
              let val group = S.groupOfExp syn exp
                  val (uses, defs) =
                    case functions
                      of [f as ((CPS.CONT|CPS.KNOWN_CONT),name,_,_,_)] =>
                           let val cont = scanCont scc f
                               fun cvt (f: CPS.function) = (#2 f, CPS.CNTt [])
                           in  addInfo (name, Kont cont);
                               ([], map cvt functions)
                           end
                       | fs =>
                           let fun scan'n'add f =
                                 addInfo (#2 f, Func (scanFunc f))
                               fun cvt (f: CPS.function) = (#2 f, CPS.FUNt)
                               (* CONSIDER: setting the fv of functions as uses
                                * *)
                           in  app scan'n'add functions;
                               ([], map cvt functions)
                           end
                  val (succ, label, re, data) = scan scc e
                  val data = process (defs, uses, data)
                  val data = deffix (functions, data)
              in  (succ, label, re, data)
              end
          | scan scc (BRANCH (test, args, label, e1, e2)) =
              let val (succ1, label1, re1, data1) = scan scc e1
                  val (succ2, label2, re2, data2) = scan scc e2
                  val stage1 = mkStage (succ1, label1, re1, data1, e1)
                  val stage2 = mkStage (succ2, label2, re2, data2, e2)
                  val data: vdata = {
                    defGP=emptyset, defFP=emptyset,
                    useGP=emptyset, useFP=emptyset,
                    fixes=[],
                    liveInGP=LV.Set.union (#liveInGP data1, #liveInGP data2),
                    liveInFP=LV.Set.union (#liveInFP data1, #liveInFP data2),
                    maxLiveGP=0, maxLiveFP=0
                  }
                  val data = process ([], args, data)
                  val trueProb =
                    case BranchPredict.predict (test, args, stage1, stage2)
                      of SOME p => p
                       | NONE => 0.5
                  val succ =
                    Branch [(stage1, trueProb), (stage2, notP trueProb)]
              in  (succ, label, re1 orelse re2, data)
              end
          | scan scc (SWITCH (v, label, exps)) =
              let (* NEEDSWORK: multi-arm branch prediction *)
                  val prob = 1.0 / real (length exps)
                  val (liveInGP, liveInFP, re, branches) =
                    foldr (fn (e, (liveInGP, liveInFP, re, branches)) =>
                      let val (succ, label, re', data) = scan scc e
                          val stage = mkStage (succ, label, re, data, e)
                      in  (LV.Set.union (liveInGP, #liveInGP data),
                           LV.Set.union (liveInFP, #liveInFP data),
                           re' orelse re,
                           (stage, prob) :: branches)
                      end
                    ) (LV.Set.empty, LV.Set.empty, false, []) exps
                  val data: vdata = {
                    defGP=emptyset, defFP=emptyset,
                    useGP=emptyset, useFP=emptyset,
                    fixes=[],
                    liveInGP=liveInGP, liveInFP=liveInFP,
                    maxLiveGP=0, maxLiveFP=0
                  }
                  val data = process ([], [v], data)
                  val succ = Branch branches
              in  (succ, label, re, data)
              end
          | scan scc (RECORD (_, fields, x, e)) =
              let val (succ, label, re, data) = scan scc e
                  val data = process ([(x, CPSUtil.BOGt)], map #1 fields, data)
              in  (succ, label, re, data)
              end
          | scan scc (SELECT (_, v, x, ty, e)) =
              let val (succ, label, re, data) = scan scc e
                  val data = process ([(x, ty)], [v], data)
              in  (succ, label, re, data)
              end
          | scan _ (OFFSET _) = raise impossible "offset"
          | scan scc (SETTER (_, args, _, e)) =
              let val (succ, label, re, data) = scan scc e
                  val data = process ([], args, data)
              in  (succ, label, re, data)
              end
          | scan scc (LOOKER (CPS.P.GETHDLR, args, x, ty, e)) =
              let val () = addInfo (x, Handler)
                  val (succ, label, re, data) = scan scc e
                  val data = process ([(x, ty)], args, data)
              in  (succ, label, re, data)
              end
          | scan scc (LOOKER (_, args, x, ty, e)
                     |ARITH  (_, args, x, ty, e)
                     |PURE   (_, args, x, ty, e)) =
              let val (succ, label, re, data) = scan scc e
                  val data = process ([(x, ty)], args, data)
              in  (succ, label, re, data)
              end
          | scan scc (RCC (_, _, _, args, rets, e)) =
              let val (succ, label, re, data) = scan scc e
                  val data = process (rets, args, data)
              in  (succ, label, re, data)
              end
        and scanCont scc (f as (_, _, args, tys, body)) =
          let val (succ, label, re, data) = scan scc body
              (* val data = process (ListPair.zipEq (args, tys), [], data) *)
              (* free-analysis depends on this *)
              val stage = mkStage (succ, label, re, data, body)
          in  Cont { cps=f, stage=stage }
          end
        and scanFunc (f as (_, _, args, tys, body)) =
          let val scc = getSCC f
              val (succ, label, re, data) = scan scc body
              val entry = mkStage (succ, label, re, data, body)
              val stages = traceStageGraph entry
          in  Function {
                cps=f, sccnum=scc, isClusterEntry=isEntry f, entry=entry,
                stages=stages, callers=ref [] (* placeholder *)
              }
          end
        and mkStage (succ, label, re, data, exp) =
          Stage {
            succs=succ,
            succlbl=label,
            preds=ref [], (* placeholder *)
            function=ref NONE, (* placeholder *)
            exp=exp,
            recursive=re,
            fixes=(#fixes data),
            defGP=(#defGP data),
            defFP=(#defFP data),
            useGP=(#useGP data),
            useFP=(#useFP data),
            liveInGP=(#liveInGP data),
            liveInFP=(#liveInFP data),
            maxLiveGP=(#maxLiveGP data),
            maxLiveFP=(#maxLiveFP data)
          }

    in  addInfo (#2 top, Func (scanFunc top))
    end

  fun convert (clusters: cluster list, syn: S.t, web: W.ctx): graph list =
    let val components = List.concatMap (SCC.topOrder' o mkGraph) clusters
        val getSCC = sccTbl components
        fun isEntry f = (* use clusters? *)
          S.isTopLevel syn f orelse not (W.isClean (W.webOfFun (web, f)))

        val info = LV.Tbl.mkTable (S.numFuns syn,
          impossible "convert: missing function or continuation")
        fun lookupFunc (f: CPS.function) =
          case LV.Tbl.find info (#2 f)
            of SOME (Func func) => (f, func)
             | SOME _ =>
                 raise impossible
                   (concat [LV.lvarName (#2 f), " has the wrong type"])
             | NONE =>
                 raise impossible
                   (concat [LV.lvarName (#2 f), " does not exist"])
        fun lookupKont (f: CPS.function) =
          case LV.Tbl.find info (#2 f)
            of SOME (Kont kont) => kont
             | SOME _ =>
                 raise impossible
                   (concat [LV.lvarName (#2 f), " has the wrong type"])
             | NONE =>
                 raise impossible
                   (concat [LV.lvarName (#2 f), " does not exist"])

        val _ = convertTop (getSCC, info, syn, web, isEntry, S.topLevel syn)

        fun convCluster (Cluster {entries, internals}): graph =
          let val roots = map (lookupFunc o #1) entries
              val nodes = map (lookupFunc o #1) internals
              val all = roots @ nodes
              val funmap = foldl (fn ((f, function), m) =>
                  CPS.FunMap.insert (m, f, function)
                ) CPS.FunMap.empty all
              val cntmap = foldl (fn ((f, function), m) =>
                  foldl
                    (fn (k as ((CPS.CONT|CPS.KNOWN_CONT), _, _, _, _), m) =>
                          CPS.FunMap.insert (m, k, lookupKont k)
                      | (_, m) => m
                  ) m (List.concat (Graph.allFixes function))
                ) CPS.FunMap.empty all
              val () = updateBackRefs funmap
          in  Graph { roots=map #2 roots, nodes=map #2 nodes, fmap=funmap, kmap=cntmap }
          end
    in  map convCluster clusters
    end
end

in (* local *)

structure ControlFlow :> CONTROL_FLOW = struct

  (* Exported types *)
  type prob = prob
  type label = label
  type cluster = cluster
  type obj = obj
  datatype graph = datatype graph
  datatype function = datatype function
  datatype cont = datatype cont
  datatype stage = datatype stage
  datatype successor = datatype successor
  datatype callee = datatype callee

  fun cluster (syn: S.t, web: W.ctx): cluster list = Cluster.cluster (syn, web)
  val _ = cluster: S.t * W.ctx -> cluster list

  val toStringC = Cluster.toString

  fun dumpInfo info = (
    print "*** info ***\n";
    LV.Tbl.appi (fn (x, info) => app print [
      LV.lvarName x, " --> ",
      case info of Handler => "hdlr" | Kont _ => "cont" | Func _ => "func",
      "\n"
    ]) info;
    print "***------***\n"
  )

  fun convert (clusters, syn, web) =
    let val graphs = Convert.convert (clusters, syn, web)
        val () = LOG(fn out =>
          ListPair.appEq (fn (cl, gr) => (
            TextIO.output (out, "****** Cluster ********\n");
            TextIO.output (out, Cluster.toString cl);
            TextIO.output (out, "\n");
            TextIO.output (out, "****** Graph ****************\n");
            let val Graph {fmap, kmap, ...} = gr
            in  app (fn s => TextIO.output (out, s)) [
                  "functions: ", Int.toString (CPS.FunMap.numItems fmap),
                  ", continuations: ", Int.toString (CPS.FunMap.numItems kmap),
                  "\n"
                ]
            end;
            TextIO.output (out, "*****************************\n")
          )) (clusters, graphs))
    in  graphs
    end
  val _ = convert: cluster list * S.t * W.ctx -> graph list

  structure SMap = Graph.SMap
  structure SSet = Graph.SSet
  structure STbl = Graph.STbl

  structure GMap = Graph.GMap
  structure GSet = Graph.GSet
  structure GTbl = Graph.GTbl

  val toStringG = Graph.toStringG
  val toStringF = Graph.toStringF
  val toStringS = Graph.toStringS
  val toStringSucc = Graph.toStringSucc
  val toStringCallee = Graph.toStringCallee
end

end (* local *)

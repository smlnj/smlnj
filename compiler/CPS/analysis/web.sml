(* web.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Deriving a closure class, or a def-use "web" (à la Muchnick), from the
 * results of the flow analysis.
 *)

structure Web :> sig
  type id = int

  type t
  type ctx
  datatype kind = User | Cont
  datatype pollution
    = Clean
        (* No storage or external-flow restriction on specialization. *)
    | Boxed
        (* Used in a data structure, which restrict the representations we can
         * choose for functions in this web (but not for their calling
         * conventions). *)
    | Escaped
        (* Requires the standard calling convention and standard representation.
         *)

  (* The information for a web. All functions and variables are partitioned into
   * disjoint webs. *)
  type info = {
    defs: CPS.function vector,
      (* the functions in this web *)
    uses: CPS.lvar vector,
      (* the variables in this web *)
    pollution: pollution,
      (* kind of pollution *)
    kind: kind
      (* user or cont *)
  }

  val calculate : CFA.result * SyntacticInfo.t -> ctx
    (* derive webs from the flow analysis *)

  val webOfVar : ctx * CPS.lvar -> t option
    (* look up a variable's web, if it has one *)
  val webOfFun : ctx * CPS.function -> t
    (* look up a function's web *)
  val callee   : ctx * CPS.lvar -> CPS.function list option
    (* get the complete set of possible callees, when known *)
  val stduser  : ctx -> t
    (* get the web for escaped user functions *)
  val stdcont  : ctx -> t
    (* get the web for escaped continuations *)

  val id        : t -> id
    (* get the web's identifier within its context *)
  val defs      : t -> CPS.function vector
    (* get the functions in the web *)
  val uses      : t -> CPS.lvar vector
    (* get the variables in the web *)
  val content   : t -> info
    (* get the web's information *)
  val pollution : t -> pollution
    (* get the web's pollution *)
  val isClean   : t -> bool
    (* test whether the web is clean *)
  val kind      : t -> kind
    (* get the web's user or continuation kind *)

  val kindOfCty : CPS.cty -> kind
    (* classify a CPS type as user or continuation *)

  val fold : (id * t * 'a -> 'a) -> 'a -> ctx -> 'a
    (* fold over the webs in a context *)
  val same : t * t -> bool
    (* test whether two webs are the same *)

  val toString : t -> string
    (* format the web's information *)

  val dumpTo   : TextIO.outstream * ctx -> unit
    (* print all webs to the given stream *)
  val dump     : ctx -> unit
    (* print all webs to standard output *)
  val dump'    : t   -> unit
    (* print all webs in this web's context *)

  structure Map : ORD_MAP where type Key.ord_key = t
  structure Set : ORD_SET where type Key.ord_key = t
  structure Tbl : MONO_HASH_TABLE where type Key.hash_key = t
end = struct
  structure S = SyntacticInfo
  structure LV = LambdaVar

  type id = int

  datatype kind = User | Cont
  datatype pollution = Clean | Boxed | Escaped

  type info = {
    defs: CPS.function vector,
    uses: CPS.lvar vector,
    pollution: pollution,
    kind: kind
  }

  datatype ctx = Ctx of {
    webs: info vector,
    funMap: id CPS.FunTbl.hash_table,
    varMap: id LV.Tbl.hash_table,
    calleeMap: CPS.function list LV.Tbl.hash_table
  }

  datatype t = T of {
    id: id,
    webs: info vector
  }

  structure Key : ORD_KEY = struct
    type ord_key = t
    fun compare (T {id=id1, ...}, T {id=id2, ...}) = Int.compare (id1, id2)
  end
  structure Map :> ORD_MAP where type Key.ord_key = t = RedBlackMapFn(Key)
  structure Set :> ORD_SET where type Key.ord_key = t = RedBlackSetFn(Key)
  structure Tbl :> MONO_HASH_TABLE where type Key.hash_key = t =
    HashTableFn(struct
      type hash_key = t
      fun hashVal (T {id, ...}) = Word.fromInt id
      fun sameKey (T{id=id1,...}, T{id=id2, ...}) = id1 = id2
    end)

  datatype info'
    = Partial of {
        defs: CPS.FunSet.set,
        uses: LV.Set.set,
        pollution: pollution,
        kind: kind
      }
    | Standard of kind
    | Sealed of id

  fun timeit str f x =
    let
      val start = Time.now ()
      val result = f x
      val stop = Time.now ()
      val diff = Time.- (stop, start)
      val () = (print (str ^ " " ^ Time.toString diff); print "\n")
    in
      result
    end

  fun timeit _ f x = f x

  (* order Clean < Boxed < Escaped *)
  fun mergePollution (Clean, x) = x
    | mergePollution (x, Clean) = x
    | mergePollution (Escaped, _) = Escaped
    | mergePollution (_, Escaped) = Escaped
    | mergePollution (Boxed, Boxed) = Boxed

  fun isCleanP Clean = true
    | isCleanP _ = false

  (* this exists because of KNOWN_CONT, which should be treated as a
   * user function (i.e. not having the privileges of continuations)
   * but is typed as a CONT. *)
  fun mergeKind (User, _) = User
    | mergeKind (_, User) = User
    | mergeKind (Cont, Cont) = Cont

  fun mergeInfo
    (Partial {defs=defs1, uses=uses1, pollution=pollution1, kind=kind1},
     Partial {defs=defs2, uses=uses2, pollution=pollution2, kind=kind2}) =
       let (* Check: this is disjoint *)
           val defs = CPS.FunSet.union (defs1, defs2)
           val uses = LV.Set.union (uses1, uses2)
           val pollution = mergePollution (pollution1, pollution2)
           val kind = mergeKind (kind1, kind2)
       in  Partial {defs=defs, uses=uses, pollution=pollution, kind=kind}
       end
    | mergeInfo (Partial _, Standard kind) = Standard kind
    | mergeInfo (Standard kind, Partial _) = Standard kind
    | mergeInfo _ = raise Fail "impossible"

  fun calculate ({lookup, flow} : CFA.result, syn) =
    let val funTbl = CPS.FunTbl.mkTable (S.numFuns syn, Fail "funmap")
        val varTbl = LV.Tbl.mkTable (S.numVars syn, Fail "varmap")
        val calleeMap = LV.Tbl.mkTable (S.numVars syn, Fail "calleeMap")

        fun insertCallee (v, {unknown=true, ...}) = ()
          | insertCallee (v, {unknown=false, known}) =
              LV.Tbl.insert calleeMap (v, known)

        val stdfunWeb = URef.uRef (Standard User)
        val stdcntWeb = URef.uRef (Standard Cont)

        fun addstdF (f, stdweb) =
          (case URef.!! stdweb
             of Partial { defs, uses, pollution, kind } =>
                  let val defs = CPS.FunSet.add (defs, f)
                      val web =
                        { defs=defs, uses=uses, pollution=pollution, kind=kind }
                  in  URef.update (stdweb, Partial web)
                  end
              | _ => raise Fail "impossible")

        fun addstdV (v, stdweb) =
          (case URef.!! stdweb
             of Partial { defs, uses, pollution, kind } =>
                  let val uses = LV.Set.add (uses, v)
                      val web =
                        { defs=defs, uses=uses, pollution=pollution, kind=kind }
                  in  URef.update (stdweb, Partial web)
                  end
              | _ => raise Fail "impossible")


        fun mkSingleF (f, kind) : info' URef.uref =
          let val web = { defs=CPS.FunSet.singleton f, uses=LV.Set.empty,
                          pollution=Clean, kind=kind }
              val elem = URef.uRef (Partial web)
          in  elem
          end

        fun mkSingleV (v, kind): info' URef.uref =
          let val web = { defs=CPS.FunSet.empty, uses=LV.Set.singleton v,
                          pollution=Clean, kind=kind }
              val elem = URef.uRef (Partial web)
          in  elem
          end

        fun initF (f, {known, escape}: CFA.variables)
          : info' URef.uref * CPS.lvar list =
          let val (kind, stdweb) =
                (case #1 f of CPS.CONT => (Cont, stdcntWeb)
                            | _ => (User, stdfunWeb))
                (* KNOWN_CONT is treated as a User *)
              val web =
                if escape then
                  stdweb
                else
                  mkSingleF (f, kind)
          in  CPS.FunTbl.insert funTbl (f, web); (web, known)
          end

        fun initV (v, {known, unknown}: CFA.functions)
          : info' URef.uref * CPS.function list =
          let val (kind, stdweb) =
                (case S.typeof syn v
                   of CPS.CNTt _ => (Cont, stdcntWeb)
                    | _ => (User, stdfunWeb))
              val web =
                if unknown then
                  stdweb
                else
                  mkSingleV (v, kind)
          in  LV.Tbl.insert varTbl (v, web); (web, known)
          end

        fun union (x, y) = (
          (* URef.unify combines contents even when the cells are equal. *)
          if URef.equal (x, y)
            then ()
            else ignore (URef.unify mergeInfo (x, y));
          x
        )

        fun hasFunTy v =
          (case S.typeof syn v
             of (CPS.CNTt _ | CPS.FUNt) => true
              | _ => false)

        val defaultW = { known=[], unknown=true } : CFA.functions

        fun initialize () =
          let val fs = S.foldF syn (fn (f, acc) => initF (f, flow f) :: acc) []
              val vs =
                S.foldV syn (fn (v, acc) =>
                  (case lookup v
                     of NONE => if hasFunTy v then
                                  initV (v, defaultW) :: acc
                                else
                                  acc
                      | SOME info =>
                          (insertCallee (v, info); initV (v, info) :: acc))
                ) []
          in  (fs, vs)
          end

        fun lookupF f = CPS.FunTbl.lookup funTbl f
        fun lookupV v = LV.Tbl.lookup varTbl v
                        handle e => (print (LV.lvarName v ^ "\n"); raise e)
        fun lookupOrInitV v =
          (case LV.Tbl.find varTbl v
             of SOME cell => cell
              | NONE => #1 (initV (v, defaultW)))

        fun processF (fcell, known) =
          let val _ = foldl (fn (v, c) => union (lookupV v, c)) fcell known
          in  ()
          end

        fun processV (vcell, known) =
          let val _ = foldl (fn (f, c) => union (lookupF f, c)) vcell known
          in  ()
          end

        fun unionStd cell =
          (case URef.!! cell
             of Sealed _ => raise Fail "unexpected sealed"
              | Partial { kind=User, ... } => ignore (union (cell, stdfunWeb))
              | Partial { kind=Cont, ... } => ignore (union (cell, stdcntWeb))
              | Standard _ => ())

        fun processCallConv (_, f, args) =
          let val f = (case f of CPS.VAR f => f | _ => raise Fail "call non-var")
              fun setStd args =
                app (fn (CPS.VAR v) =>
                        (case LV.Tbl.find varTbl v
                           of SOME cell => unionStd cell
                            | NONE => ())
                      | _ => ()) args
              fun align (formals, tys, actuals) =
                let fun go ([], [], []) = ()
                      | go (f :: formals, t :: tys, a :: actuals) =
                          (case (t, a)
                             of ((CPS.FUNt | CPS.CNTt _), CPS.VAR a) =>
                                let val fcell = lookupV f
                                    val acell = lookupOrInitV a
                                in  union (fcell, acell);
                                    go (formals, tys, actuals)
                                end
                              | _ => go (formals, tys, actuals))
                      | go _ = raise ListPair.UnequalLengths
                in  go (formals, tys, actuals)
                end
          in  case lookup f
                of (NONE | SOME { unknown=true, ... })=> setStd args
                 | SOME { known, unknown=false } =>
                     app (fn (_, _, formals, tys, _) =>
                            if List.length formals = List.length args
                              then align (formals, tys, args)
                              else ()
                     ) known
          end

        fun processBox () =
          let (* QUESTION: should isBoxExp be more precise? *)
              fun isBoxExp (CPS.RECORD _) = true
                | isBoxExp (CPS.SETTER _) = true
                | isBoxExp (CPS.PURE _) = true
                | isBoxExp (CPS.RCC _) = true
                | isBoxExp _ = false
              fun inBox v =
                let val uses = S.usePoints syn v
                in  CPS.Set.exists isBoxExp uses
                end
              val dummyBoxWeb = Partial {
                defs=CPS.FunSet.empty,
                uses=LV.Set.empty,
                pollution=Boxed,
                kind=User (* though Cont is the BOT elem, CONT can't be boxed *)
              }
              fun check'n'update (v, vcell) =
                if inBox v then
                  URef.update (vcell, mergeInfo (URef.!! vcell, dummyBoxWeb))
                else
                  ()
          in  LV.Tbl.appi check'n'update varTbl
          end

        fun build (fs, vs) =
          (app processF fs; app processV vs; S.appApp syn processCallConv;
           processBox ())

        fun finalize () =
          let fun convertWeb { defs, uses, pollution, kind } : info =
                if LV.Set.numItems uses = 1 andalso isCleanP pollution then
                  (* Ensuring known webs are user webs *)
                  { defs=Vector.fromList (CPS.FunSet.listItems defs),
                    uses=Vector.fromList (LV.Set.listItems uses),
                    pollution=pollution,
                    kind=User }
                else
                  { defs=Vector.fromList (CPS.FunSet.listItems defs),
                    uses=Vector.fromList (LV.Set.listItems uses),
                    pollution=pollution,
                    kind=kind }

              fun collectF (f, cell, (currID, webs, stdfuns, stdcnts)) =
                (case URef.!! cell
                   of Partial info =>
                        let val web = convertWeb info
                            val () = URef.update (cell, Sealed currID)
                        in  (currID + 1, web :: webs, stdfuns, stdcnts)
                        end
                    | Standard User => (currID, webs, f :: stdfuns, stdcnts)
                    | Standard Cont => (currID, webs, stdfuns, f :: stdcnts)
                    | _ => (currID, webs, stdfuns, stdcnts))

              fun collectV (v, cell, (currID, webs)) =
                (case URef.!! cell
                   of Partial info =>
                        raise Fail
                          "webs without a function and does not escape????"
                    | _ => (currID, webs))

              fun removeCell cell =
                (case URef.!! cell
                   of Partial _ => raise Fail "partial remaining"
                    | Standard _ => raise Fail "standard remaining"
                    | Sealed id => id)

              val (len, webs, stdfuns, stdcnts) =
                CPS.FunTbl.foldi collectF (2, [], [], []) funTbl
              (* val (len, webs) = LV.Tbl.foldi collectV (len, webs) varTbl *)

              val web0 =
                (URef.update (stdfunWeb, Sealed 0);
                 { pollution=Escaped, kind=User,
                   defs=Vector.fromList (rev stdfuns), uses= #[] })

              val web1 =
                (URef.update (stdcntWeb, Sealed 1);
                 { pollution=Escaped, kind=Cont,
                   defs=Vector.fromList (rev stdcnts), uses= #[] })

              (* val () = if len <> List.length webs then raise Fail "len?" else () *)
          in  (Vector.fromList ([web0, web1] @ List.rev webs),
               CPS.FunTbl.map removeCell funTbl,
               LV.Tbl.map removeCell varTbl)
          end

        val (webs, funMap, varMap) =
          let val (fs, vs) = timeit "init" initialize ()
              val () = timeit "build" build (fs, vs);
          in  timeit "final" finalize ()
          end
    in  Ctx { webs=webs, funMap=funMap, varMap=varMap, calleeMap=calleeMap }
    end

  fun webOfVar (Ctx { varMap, webs, ... }, v) =
    (case LV.Tbl.find varMap v
       of SOME id => SOME (T { id=id, webs=webs })
        | NONE => NONE)

  fun webOfFun (Ctx { funMap, webs, ... }, f) =
    (case CPS.FunTbl.find funMap f
       of SOME id => T { id=id, webs=webs }
        | NONE => raise Fail ("No web info for " ^ LV.lvarName (#2 f)))

  fun stduser (Ctx { webs, ... }) = T { id=0, webs=webs }

  fun stdcont (Ctx { webs, ... }) = T { id=1, webs=webs }

  fun callee (Ctx { calleeMap, ... }, v) = LV.Tbl.find calleeMap v

  fun content (T { webs, id }) = Vector.sub (webs, id)
  fun id      (T { id=id', ... }) = id'

  fun mapL f vector = Vector.foldr (fn (v, xs) => f v :: xs) [] vector
  val _ = mapL : ('a -> 'b) -> 'a vector -> 'b list

  val defs = #defs o content
  val uses = #uses o content
  val pollution = #pollution o content
  val kind = #kind o content
  val isClean = isCleanP o pollution

  fun fold f zero (Ctx { webs, funMap, varMap, calleeMap }) =
    let fun f' (id, info, zero) = f (id, T {id=id, webs=webs}, zero)
    in  Vector.foldli f' zero webs
    end

  fun same (T {id=id1, ...}, T {id=id2, ...}) = id1 = id2

  fun kindOfCty (CPS.CNTt _) = Cont
    | kindOfCty _ = User

  val idToString = Int.toString

  fun infoToString (id, {defs, uses, pollution, kind}: info) =
    let val fs = String.concatWith "," (mapL (LV.lvarName o #2) defs)
        val vs = String.concatWith "," (mapL LV.lvarName uses)
        val polluted =
          case pollution
            of Clean => ""
             | Boxed => " (boxed)"
             | Escaped => " (escaped)"
        val kind = case kind of User => "user" | Cont => "cont"
    in  concat [
          "Web #", Int.toString id, " ", kind, polluted, "\n",
          "  defs: [", fs, "]\n",
          "  uses: [", vs, "]\n"
        ]
    end

  fun toString (T { webs, id }) = infoToString (id, Vector.sub (webs, id))

  fun stats (webs: info vector) =
    let val (knownU, knownC) =
          Vector.foldl (fn ({kind, pollution,...}, (u, c)) =>
            (case (kind, pollution)
               of (_, Escaped) => (u, c)
                | (User, _) => (u + 1, c)
                | (Cont, _) => (u, c + 1))
          ) (0, 0) webs
    in  concat [
          "#KnownUser=", Int.toString knownU,
          "#KnownCont=", Int.toString knownC
        ]
    end

  fun dumpTo (out, Ctx { webs, ... }) = (
    Vector.appi (fn info => TextIO.output (out, infoToString info)) webs;
    TextIO.output (out, stats webs ^ "\n")
  )

  fun dump ctx = dumpTo (TextIO.stdOut, ctx)

  fun dump' (T { webs, ... }) = (
    Vector.appi (print o infoToString) webs;
    print (stats webs); print "\n"
  )

end

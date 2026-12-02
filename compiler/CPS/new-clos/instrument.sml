(* instrument.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Insert instrumentation code for tracing allocations.
 *)

structure Instrumentation :> sig
  datatype kind = Variable | Null | Record of shape
  withtype shape = kind list

  type info = (LambdaVar.lvar * kind) list

  val instrument : (CPS.function -> info) * CPS.function -> CPS.function
end = struct
  structure LV = LambdaVar

  datatype kind = Variable | Null | Record of shape
  withtype shape = kind list

  type info = (LambdaVar.lvar * kind) list

  datatype usage = Unused | Move | Compute | Link | Mixed
  fun joinUsage (Unused, x) = x
    | joinUsage (x, Unused) = x
    | joinUsage (_, Mixed) = Mixed
    | joinUsage (Mixed, _) = Mixed
    | joinUsage (Compute, Compute) = Compute
    | joinUsage (Link, Link) = Link
    | joinUsage (Move, Move) = Move
    | joinUsage (_, _) = Mixed
  fun usageToString Unused = "unused"
    | usageToString Move   = "move"
    | usageToString Compute = "compute"
    | usageToString Link    = "link"
    | usageToString Mixed = "mixed"

  fun kindToString Variable = "V"
    | kindToString Null = "N"
    | kindToString (Record kinds) =
        "(" ^ String.concatWithMap "," kindToString kinds ^ ")"

  val infoToString =
    String.concat o (map (fn (v, k) =>
      "  " ^ LV.lvarName v ^ ": " ^ kindToString k ^ "\n"
    ))

  fun trace msgs = app print msgs
  fun trace _ = ()

  structure C :> sig
    type ctx

    val new : info * CPS.fun_kind -> ctx
    val visitSelect : ctx * int * CPS.value * LV.lvar -> ctx
    val visitRecord
      : ctx * CPS.record_kind * (CPS.value * CPS.accesspath) list * LV.lvar
     -> ctx
    val dump : ctx -> unit
    val recordCompute : ctx * LV.lvar -> ctx
    val loads : ctx -> usage LV.Map.map
    val allocs : ctx -> (LV.lvar * CPS.record_kind * int) list
    val dataAllocs : ctx -> int
    val funkind : ctx -> CPS.fun_kind
  end = struct
    type ctx = {
      env: kind LV.Map.map,
      loads: usage LV.Map.map,
      allocs: (LV.lvar * CPS.record_kind * int) list,
      dataAllocs: int,
      funkind: CPS.fun_kind
    }

    fun new (kinds: info, funkind: CPS.fun_kind) : ctx =
      { env=foldl LV.Map.insert' LV.Map.empty kinds,
        loads=LV.Map.empty,
        allocs=[],
        dataAllocs=0,
        funkind=funkind
      }

    val markUsage = LV.Map.insertWith joinUsage

    fun recordLoad (c as { env, loads, allocs, dataAllocs, funkind }: ctx, v) =
      { env=env, loads=markUsage (loads, v, Unused), allocs=allocs,
        dataAllocs=dataAllocs, funkind=funkind }

    fun recordMove (c as { env, loads, allocs, dataAllocs, funkind }: ctx, v) =
      if LV.Map.inDomain (loads, v) then
        { env=env, loads=markUsage (loads, v, Move), allocs=allocs,
          dataAllocs=dataAllocs, funkind=funkind }
      else
        c

    fun recordCompute (c as { env, loads, allocs, dataAllocs, funkind }: ctx, v) =
      if LV.Map.inDomain (loads, v) then
        { env=env, loads=markUsage (loads, v, Compute), allocs=allocs,
          dataAllocs=dataAllocs, funkind=funkind }
      else
        c

    fun markLink (loads, src) =
      (case LV.Map.find (loads, src)
         of NONE => loads
          | SOME usage => LV.Map.insert (loads, src, joinUsage (usage, Link)))

    fun recordAlloc ({ env, loads, allocs, dataAllocs, funkind }: ctx, name, kind, size) =
      { env=env, loads=loads, allocs=(name, kind, size)::allocs,
        dataAllocs=dataAllocs, funkind=funkind }

    fun recordDataAllocs ({ env, loads, allocs, dataAllocs, funkind }: ctx, size) =
      { env=env, loads=loads, allocs=allocs, dataAllocs=dataAllocs + size,
        funkind=funkind }

    fun visitSelect (c as { env, loads, allocs, dataAllocs, funkind }: ctx, i, CPS.VAR src, dest) =
        (case LV.Map.find (env, src)
           of NONE => (trace [LV.lvarName src, " uninteresting\n"];
                       recordCompute (c, src))
            | SOME (Record kinds) =>
                let val kind = List.nth (kinds, i)
                               handle Subscript =>
                                 (trace [LV.lvarName src, " out of bound\n"];
                                  raise Subscript)
                in  { env=LV.Map.insert (env, dest, kind),
                      loads=markUsage (markLink (loads, src), dest, Unused),
                      allocs=allocs, dataAllocs=dataAllocs, funkind=funkind }
                end
            | SOME _ => (trace [LV.lvarName src, " coincidental\n"];
                         recordCompute (c, src)))
      | visitSelect (c, _, _, _) = c

    val tmpName = Symbol.varSymbol "tmpPath"
    fun mktmp () = LV.namedLvar tmpName

    fun visitRecord (c: ctx, kind, fields, dest) =
      let fun doPath (k, x, CPS.OFFp 0, c) = k (c, x)
            | doPath (k, _, CPS.OFFp _, _) = raise Fail "no"
            | doPath (k, x, CPS.SELp (_, pth), c) =
                let val tmpname = mktmp ()
                in  doPath (k, tmpname, pth, recordLoad (c, tmpname))
                end
          fun doField k ((CPS.VAR x, pth), c) = doPath (k, x, pth, c)
            | doField k (_, c) = c
      in  case kind
            of (CPS.RK_VECTOR | CPS.RK_RECORD) =>
                 foldl (doField recordCompute)
                       (recordDataAllocs (c, List.length fields + 1))
                       fields
             | _ =>
                 let val c = foldl (doField recordMove) c fields
                 in  recordAlloc (c, dest, kind, List.length fields + 1)
                     (* + 1 for the header word *)
                 end
      end

    fun fkToString CPS.CONT = "std_cont"
      | fkToString CPS.KNOWN = "known"
      | fkToString CPS.KNOWN_REC = "known_rec"
      | fkToString CPS.KNOWN_CHECK = "known_chk"
      | fkToString CPS.KNOWN_TAIL = "known_tail"
      | fkToString CPS.KNOWN_CONT = "known_cont"
      | fkToString CPS.ESCAPE = "std"
      | fkToString CPS.NO_INLINE_INTO = "noinline"

    fun dump ({ env, loads, allocs, dataAllocs, funkind }: ctx) =
      (app print ["== KIND (", fkToString funkind, ") ==\n"];
       print "== LOADS ==\n";
       LV.Map.appi (fn (name, usage) =>
         app print [LV.lvarName name, " : ", usageToString usage, "\n"]
       ) loads;
       print "== ALLOCS ==\n";
       List.app (fn (name, _, sz) =>
         app print [LV.lvarName name, " : ", Int.toString sz, "\n"]
       ) allocs;
       app print ["== DATA ALLOCS = ", Int.toString dataAllocs, "\n"];
       print "== END ==\n";
       ())

    fun loads (x: ctx) = #loads x
    fun allocs (x: ctx) = #allocs x
    fun dataAllocs (x: ctx) = #dataAllocs x
    fun funkind (x: ctx) = #funkind x
  end

  structure Code :> sig
    val schema1 : C.ctx -> CPS.cexp -> CPS.cexp
    val schema2 : C.ctx -> CPS.cexp -> CPS.cexp
    val schema3 : C.ctx -> CPS.cexp -> CPS.cexp
  end = struct
    open CPS
    val tmpName = Symbol.varSymbol "instrument"
    fun var () = LV.namedLvar tmpName

    val bogusTy = CPSUtil.BOGt
    val uintKd  = P.UINT (Target.mlValueSz)
    val uintTy  = { sz=Target.mlValueSz, tag=false }
    val uintCty = NUMt { sz=Target.mlValueSz, tag=false }

    fun getvar k =
      let val v = var ()
      in  LOOKER (P.GETVAR, [], v, bogusTy, k v)
      end

    fun num i = NUM { ival=IntInf.fromInt i, ty=uintTy }
    fun idx i = num (i * Target.mlValueSz div 8)

    fun increment (varptr, i, incr, cexp) =
      let val curr = var ()
          val new = var ()
      in  LOOKER (P.RAWLOAD { kind=uintKd }, [VAR varptr, idx i], curr, uintCty,
            PURE (P.PURE_ARITH { oper=P.ADD, kind=uintKd },
                  [VAR curr, num incr], new, uintCty,
              SETTER (P.RAWSTORE { kind=uintKd }, [VAR varptr, idx i, VAR new],
                      cexp)))
      end

    fun updateList xs =
      if List.all (fn x => x = 0) xs then
        Fn.id
      else
        fn cexp =>
         getvar (fn vptr =>
           List.foldri (fn (i, value, cexp) =>
             if value = 0 then
               cexp
             else
               increment (vptr, i, value, cexp)
           ) cexp xs
         )

    fun schema1 (ctx: C.ctx) =
      (* [
       *  #sz of closure allocation,
       *  #loads/compute,
       *  #loads/move,
       *  #loads/link,
       *  #loads/mixed
       * ] *)
      let val closureAllocs =
            foldl (fn ((_, _, sz), sum) => sz + sum) 0 (C.allocs ctx)
          val (compute, move, link, mixed) =
            LV.Map.foldl (fn (usage, (c, m, l, b)) =>
              (case usage
                 of Unused  => (c, m, l, b) (* raise Fail "unused" *)
                  | Compute => (c + 1, m, l, b)
                  | Move    => (c, m + 1, l, b)
                  | Link    => (c, m, l + 1, b)
                  | Mixed   => (c, m, l, b + 1))
            ) (0, 0, 0, 0) (C.loads ctx)
          val () = trace [String.concatWithMap "," Int.toString [closureAllocs,
          compute, move, link, mixed], "\n"]
      in  updateList [closureAllocs, compute, move, link, mixed]
      end

    fun schema2 (ctx: C.ctx) =
      (* [
       *  #sz of closure allocation,
       *  #loads/compute,
       *  #loads/move,
       *  #loads/link,
       *  #loads/mixed
       * ] *)
      let val closureAllocs =
            foldl (fn ((_, _, sz), sum) => sz + sum) 0 (C.allocs ctx)
          val (compute, move, link, mixed) =
            LV.Map.foldl (fn (usage, (c, m, l, b)) =>
              (case usage
                 of Unused  => (c, m, l, b) (* raise Fail "unused" *)
                  | Compute => (c + 1, m, l, b)
                  | Move    => (c, m + 1, l, b)
                  | Link    => (c, m, l + 1, b)
                  | Mixed   => (c, m, l, b + 1))
            ) (0, 0, 0, 0) (C.loads ctx)
          val data = C.dataAllocs ctx
          (* val () = trace [String.concatWithMap "," Int.toString [closureAllocs, *)
          (* compute, move, link, mixed], "\n"] *)
      in  updateList [closureAllocs, compute, move, link, mixed, data]
      end

    fun schema3 (ctx: C.ctx) =
      (* Scheme3 studies the differences between continuations and user
       * functions.
       * [ #user closure creation,
       *   #user closure sz (with header),
       *   #user closure destructs,
       *   #user closure loads,
       *   ...#cont
       *   ...#known ] *)
      let val allocs = C.allocs ctx
          val (numUser, userSz, numCont, contSz, numKnown, knownSz) =
            foldl (fn ((_, kind, sz), (nu, us, nc, cs, nk, ks)) =>
              (case kind
                 of CPS.RK_CONT => (nu, us, nc + 1, cs + sz, nk, ks)
                  | CPS.RK_KNOWN => (nu, us, nc, cs, nk + 1, ks + sz)
                  | CPS.RK_ESCAPE => (nu + 1, us + sz, nc, cs, nk, ks)
                  | (CPS.RK_RAWBLOCK | CPS.RK_RAW64BLOCK) =>
                      (nu, us, nc, cs, nk, ks) (* ignore untagged *)
                  | (CPS.RK_FCONT | CPS.RK_VECTOR | CPS.RK_RECORD) =>
                      raise Fail "impossible")
            ) (0, 0, 0, 0, 0, 0) allocs
          val (userD, contD, knownD) =
            (case C.funkind ctx
               of CPS.CONT => (0, 1, 0)
                | CPS.KNOWN => (0, 0, 1)
                | _ => (1, 0, 0))
          val ld = LV.Map.foldl (fn (use, sum) =>
              (case use
                 of Link => sum
                  | Unused => raise Fail "check"
                  | _ => sum + 1)
            ) 0 (C.loads ctx)
          val (userLd, contLd, knownLd) = (userD * ld, contD * ld, knownD * ld)
      in  updateList [
            numUser, userSz, userD, userLd,
            numCont, contSz, contD, contLd,
            numKnown, knownSz, knownD, knownLd
          ]
      end

  end

  fun values (ctx, []) = ctx
    | values (ctx, CPS.VAR x :: vs) = values (C.recordCompute (ctx, x), vs)
    | values (ctx, _ :: vs) = values (ctx, vs)

  fun instrument (lookupInfo, (kind, name, args, tys, body)) =
    let fun fix (f as (kind, name, args, tys, body)) =
              let val ctx = C.new (lookupInfo f, kind)
                  val () = trace ["IN ", LV.lvarName name, "\n"]
                  val () = trace [infoToString (lookupInfo f)]
              in  (kind, name, args, tys, exp (ctx, body))
              end
        and exp (ctx, CPS.RECORD (kind, fields, name, e)) =
              let val e' = exp (C.visitRecord (ctx, kind, fields, name), e)
              in  CPS.RECORD (kind, fields, name, e')
              end
          | exp (ctx, CPS.SELECT (i, v, x, ty, e)) =
              let val e' = exp (C.visitSelect (ctx, i, v, x), e)
              in  CPS.SELECT (i, v, x, ty, e')
              end
          | exp (ctx, CPS.OFFSET _) = raise Fail "no"
          | exp (ctx, CPS.APP (f, args)) =
              let val ctx = values (ctx, f :: args)
                  (* val () = print (PPCps.value2str f ^ "(" ^ *)
                  (* String.concatWithMap "," PPCps.value2str args ^ ")\n") *)
                  (* val () = C.dump ctx *)
                  val hdr = Code.schema2 ctx
              in  hdr (CPS.APP (f, args))
              end
          | exp (ctx, CPS.FIX (functions, e)) =
              let val functions' = map fix functions
                  val e' = exp (ctx, e)
              in  CPS.FIX (functions', e')
              end
          | exp (ctx, CPS.SWITCH (v, id, exps)) =
              let val ctx = values (ctx, [v])
                  val exps' = map (fn e => exp (ctx, e)) exps
              in  CPS.SWITCH (v, id, exps')
              end
          | exp (ctx, CPS.BRANCH (br, args, id, e1, e2)) =
              let val ctx = values (ctx, args)
                  val e1' = exp (ctx, e1)
                  val e2' = exp (ctx, e2)
              in  CPS.BRANCH (br, args, id, e1', e2')
              end
          | exp (ctx, CPS.SETTER (st, args, e)) =
              let val ctx = values (ctx, args)
                  val e'  = exp (ctx, e)
              in  CPS.SETTER (st, args, e')
              end
          | exp (ctx, CPS.LOOKER (lk, args, x, ty, e)) =
              let val ctx = values (ctx, args)
                  val e'  = exp (ctx, e)
              in  CPS.LOOKER (lk, args, x, ty, e')
              end
          | exp (ctx, CPS.ARITH (ar, args, x, ty, e)) =
              let val ctx = values (ctx, args)
                  val e'  = exp (ctx, e)
              in  CPS.ARITH (ar, args, x, ty, e')
              end
          | exp (ctx, CPS.PURE (pr, args, x, ty, e)) =
              let val ctx = values (ctx, args)
                  val e'  = exp (ctx, e)
              in  CPS.PURE (pr, args, x, ty, e')
              end
          | exp (ctx, CPS.RCC (b, s, p, args, rets, e)) =
              let val ctx = values (ctx, args)
                  val e'  = exp (ctx, e)
              in  CPS.RCC (b, s, p, args, rets, e')
              end
        val body = exp (C.new ([], kind), body)
    in  (kind, name, args, tys, body)
    end

end

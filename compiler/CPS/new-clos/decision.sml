(* decision.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * The representation of a closure decision.
 *)

structure ClosureDecision = struct
  structure LV = LambdaVar
  structure S = SyntacticInfo

  structure EnvID :> sig
    type t

    val new : unit -> t
    val wrap : LV.lvar -> t
    val unwrap : t -> LV.lvar
    val dup    : t -> t
    val toString : t -> string
    val compare : t * t -> order
    val same : t * t -> bool

    structure Map : ORD_MAP where type Key.ord_key = t
    structure Set : ORD_SET where type Key.ord_key = t
    structure Tbl : MONO_HASH_TABLE where type Key.hash_key = t
    structure MonoSet : MONO_HASH_SET where type Key.hash_key = t
  end = struct
    type t = LV.lvar

    val new = LV.mkLvar
    val wrap = Fn.id
    val unwrap = Fn.id
    val toString = LV.lvarName
    val dup = LV.dupLvar
    val compare = LV.compare
    val same = LV.same

    structure Map = LV.Map
    structure Set = LV.Set
    structure Tbl = LV.Tbl
    structure MonoSet = HashSetFn(LV.Tbl.Key)
  end

  (* Layouts describe how captured values are supplied to functions. An EnvID
   * names an environment object whose contents are described in heap. Sharing
   * an EnvID between layouts expresses sharing of that object at runtime. *)
  datatype slot
    = EnvID of EnvID.t
        (* A pointer to another environment object. *)
    | Var of LV.lvar * CPS.cty
        (* The value bound to this source variable. *)
    | Expand of LV.lvar * int * CPS.cty
        (* Component i of the variable's expanded representation. The actual
         * slot is resolved from its protocol during transformation. *)
    | ExpandAny of CPS.function
        (* Provisional expansion; must be resolved before transformation. *)
    | Code of CPS.function
        (* The function's code label. *)
    | NullGP
        (* Padding for a general-purpose slot unused by this function. *)
    | NullFP
        (* Padding for an unused floating-point slot. Both kinds of padding
         * preserve the web's interface without capturing another value. *)

  datatype object = Record of slot list * bool (* shared *)
                  | RawBlock of slot list * CPS.record_kind
                  | MixedBlock of slot list * slot list * bool
                      (* Scanned prefix, raw suffix, and sharing flag. *)

  fun objectSlots (Record (slots, _)) = slots
    | objectSlots (RawBlock (slots, _)) = slots
    | objectSlots (MixedBlock (ptrs, raws, _)) = ptrs @ raws

  datatype code
    = Direct of CPS.function
        (* A known entry with no separate code-pointer argument. *)
    | KnownPointer of CPS.function
        (* The entry is known, but its protocol still takes a code pointer. *)
    | Pointer of CPS.lvar
        (* The entry is supplied by this variable. *)
    | SelectFrom of { env: int, selects: int list }
        (* Select the entry through environment argument env, following the
         * field indices in selects. *)

  datatype environment
    = Boxed of EnvID.t
        (* The environment is passed as one pointer. *)
    | Flat of slot list
        (* The environment components are passed individually. *)
    | FlatAny of EnvID.t
        (* Provisional environment; must be resolved before transformation. *)

  datatype closure = Closure of { code: code, env: environment }

  type repr = closure      CPS.FunMap.map
    (* The representation chosen for each function. *)
  type allo = EnvID.t list S.Group.Map.map
    (* Objects allocated at each FIX, in execution order. An object's fields
     * may use pointers allocated earlier in this list. *)
  type heap = object       EnvID.Map.map
    (* The contents of each environment object. Removing one requires
     * repairing both the references to it and its allocation list. *)

  datatype t = T of { repr: repr, allo: allo, heap: heap }

  fun slotToString (Var (v, ty)) =
        concat ["[V(", CPSUtil.ctyToString ty, ")]", LV.lvarName v]
    | slotToString (Code c) = concat ["[L]", LV.lvarName (#2 c)]
    | slotToString (Expand (v, i, ty)) =
        concat ["[CS(", CPSUtil.ctyToString ty, ")]", LV.lvarName v,
                "#", Int.toString i]
    | slotToString (ExpandAny f) =
        concat ["[CSANY]", LV.lvarName (#2 f)]
    | slotToString NullGP = "Null"
    | slotToString NullFP = "0.0"
    | slotToString (EnvID e) = concat ["[E]", EnvID.toString e]

  fun codeToS (Direct f) = LV.lvarName (#2 f)
    | codeToS (Pointer v) = concat ["(*", LV.lvarName v, ")"]
    | codeToS (SelectFrom {env, selects}) =
        concat ["(*", Int.toString env, ".",
                String.concatWithMap "." Int.toString selects, ")"]
    | codeToS (KnownPointer f) = concat ["@", LV.lvarName (#2 f)]

  fun envToS (Boxed e) = EnvID.toString e
    | envToS (Flat slots) = String.concatWithMap "," slotToString slots ^ ","
    | envToS (FlatAny e) = "<any>" ^ EnvID.toString e

  fun envToSlots (Boxed e) = [EnvID e]
    | envToSlots (Flat slots) = slots
    | envToSlots (FlatAny e) = [EnvID e]

  fun compareSlot (EnvID e1, EnvID e2) = EnvID.compare (e1, e2)
    | compareSlot (EnvID _, _) = GREATER
    | compareSlot (_, EnvID _) = LESS
    | compareSlot (Var (v1, _), Var (v2, _)) = LV.compare (v1, v2)
    | compareSlot (Var _, _) = GREATER
    | compareSlot (_, Var _) = LESS
    | compareSlot (Expand (v1, i1, _), Expand (v2, i2, _)) =
        (case LV.compare (v1, v2)
           of EQUAL => Int.compare (i1, i2)
            | order => order)
    | compareSlot (Expand _, _) = GREATER
    | compareSlot (_, Expand _) = LESS
    | compareSlot (ExpandAny f1, ExpandAny f2) = LV.compare (#2 f1, #2 f2)
    | compareSlot (ExpandAny _, _) = GREATER
    | compareSlot (_, ExpandAny _) = LESS
    | compareSlot (Code (_, name1, _, _, _), Code (_, name2, _, _, _)) =
        LV.compare (name1, name2)
    | compareSlot (Code _, _) = GREATER
    | compareSlot (_, Code _) = LESS
    | compareSlot (NullGP, NullGP) = EQUAL
    | compareSlot (NullGP, _) = GREATER
    | compareSlot (_, NullGP) = LESS
    | compareSlot (NullFP, NullFP) = EQUAL

  structure SlotKey : ORD_KEY = struct
    type ord_key = slot
    val compare = compareSlot
  end

  structure SlotSet = RedBlackSetFn(SlotKey)
  structure SlotMap = RedBlackMapFn(SlotKey)

  fun closureToS (Closure {code, env}) =
    concat [codeToS code, "(", envToS env, "...)"]

  fun dumpTo (out, T { repr, allo, heap }, syn) =
    let
      val p = app (fn s => TextIO.output (out, s))
      val cwm = String.concatWithMap
      val tyToS = CPSUtil.ctyToString
      fun printSlot (indent, slot, printed) =
        (case slot
           of Var (v, ty) => p [indent, "Var ", LV.lvarName v, tyToS ty, "\n"]
            | Code c => p [indent, "Lab ", LV.lvarName (#2 c), "\n"]
            | Expand (v, i, ty) =>
                p [indent, "Expand #", Int.toString i, " of ", LV.lvarName v,
                   "(", tyToS ty, ")\n"]
            | ExpandAny f =>
                p [indent, "ExpandAny of ", LV.lvarName (#2 f), "\n"]
            | NullGP => p [indent, "Null\n"]
            | NullFP => p [indent, "0.0\n"]
            | EnvID e =>
                (p [indent, "Env ", EnvID.toString e, ":"];
                 if EnvID.MonoSet.member (printed, e) then
                   p [" <seen>\n"]
                 else (
                   p ["\n"];
                   EnvID.MonoSet.add (printed, e);
                   printObject ("  " ^ indent, EnvID.Map.lookup (heap, e),
                                printed))))
      and printSlots (indent, slots, printed) =
        app (fn s => printSlot (indent, s, printed)) slots
      and printObject (indent, obj, printed) =
        (case obj
           of Record (slots, shared) =>
                (p ["  ", indent, if shared then "<shared>\n" else
                   "<private>\n"];
                 printSlots ("  " ^ indent, slots, printed))
            | MixedBlock (ptrs, raws, _) =>
                (p [indent, "MixedBlock:\n"];
                 printSlots ("  " ^ indent, ptrs @ raws, printed))
            | RawBlock (slots, _) =>
                (p [indent, "RawBlock: "];
                 printSlots ("  " ^ indent, slots, printed)))

      fun kindToS CPS.CONT = "std_cont"
        | kindToS CPS.KNOWN = "known"
        | kindToS CPS.KNOWN_REC = "known_rec"
        | kindToS CPS.KNOWN_CHECK = "known_chk"
        | kindToS CPS.KNOWN_TAIL = "known_tail"
        | kindToS CPS.KNOWN_CONT = "known_cont"
        | kindToS CPS.ESCAPE = "std"
        | kindToS CPS.NO_INLINE_INTO = "noinline"

      fun funname ((kind, name, _, _, _): CPS.function) =
        concat [LV.lvarName name, "(", kindToS kind, ")"]

      fun printGroup group =
        let val functions = Vector.toList (S.groupFun syn group)
            val () = p ["Group [", cwm "," funname functions, "]:\n"]
            val printed = EnvID.MonoSet.mkEmpty 8
            val alloc = Option.getOpt (S.Group.Map.find (allo, group), [])
            val () = p ["  Allocating: [", cwm "," EnvID.toString alloc, "]\n"]
            val () = app (fn f =>
              let val cl as Closure { env, ... } = CPS.FunMap.lookup (repr, f)
              in  p ["  ", LV.lvarName (#2 f), " represented as ",
                     closureToS cl, ":\n"];
                  printSlots ("    ", envToSlots env, printed)
              end) functions
        in  ()
        end
    in
      Vector.app printGroup (S.groups syn)
    end
  fun dump (dec, syn) = dumpTo (TextIO.stdOut, dec, syn)

  fun dumpOneTo (out, T { repr, allo, heap }, syn, grp) =
    let
      val p = app (fn s => TextIO.output (out, s))
      val cwm = String.concatWithMap
      val tyToS = CPSUtil.ctyToString
      fun printSlot (indent, slot, printed) =
        (case slot
           of Var (v, ty) => p [indent, "Var ", LV.lvarName v, tyToS ty, "\n"]
            | Code c => p [indent, "Lab ", LV.lvarName (#2 c), "\n"]
            | Expand (v, i, ty) =>
                p [indent, "Expand #", Int.toString i, " of ", LV.lvarName v,
                   "(", tyToS ty, ")\n"]
            | ExpandAny f =>
                p [indent, "ExpandAny of ", LV.lvarName (#2 f), "\n"]
            | NullGP => p [indent, "Null\n"]
            | NullFP => p [indent, "0.0\n"]
            | EnvID e =>
                (p [indent, "Env ", EnvID.toString e, ":"];
                 if EnvID.MonoSet.member (printed, e) then
                   p [" <seen>\n"]
                 else (
                   p ["\n"];
                   EnvID.MonoSet.add (printed, e);
                   printObject ("  " ^ indent, EnvID.Map.lookup (heap, e),
                                printed))))
      and printSlots (indent, slots, printed) =
        app (fn s => printSlot (indent, s, printed)) slots
      and printObject (indent, obj, printed) =
        (case obj
           of Record (slots, shared) =>
                (p ["  ", indent, if shared then "<shared>\n" else
                   "<private>\n"];
                 printSlots ("  " ^ indent, slots, printed))
            | MixedBlock (ptrs, raws, _) =>
                (p [indent, "MixedBlock:\n"];
                 printSlots ("  " ^ indent, ptrs @ raws, printed))
            | RawBlock (vs, _) =>
                (p [indent, "RawBlock:\n"];
                 printSlots ("  " ^ indent, vs, printed)))

      fun kindToS CPS.CONT = "std_cont"
        | kindToS CPS.KNOWN = "known"
        | kindToS CPS.KNOWN_REC = "known_rec"
        | kindToS CPS.KNOWN_CHECK = "known_chk"
        | kindToS CPS.KNOWN_TAIL = "known_tail"
        | kindToS CPS.KNOWN_CONT = "known_cont"
        | kindToS CPS.ESCAPE = "std"
        | kindToS CPS.NO_INLINE_INTO = "noinline"

      fun funname ((kind, name, _, _, _): CPS.function) =
        concat [LV.lvarName name, "(", kindToS kind, ")"]

      fun printGroup group =
        let val functions = Vector.toList (S.groupFun syn group)
            val () = p ["Group [", cwm "," funname functions, "]:\n"]
            val printed = EnvID.MonoSet.mkEmpty 8
            val alloc = Option.getOpt (S.Group.Map.find (allo, group), [])
            val () = p ["  Allocating: [", cwm "," EnvID.toString alloc, "]\n"]
            val () = app (fn f =>
              let val cl as Closure { env, ... } = CPS.FunMap.lookup (repr, f)
              in  p ["  ", LV.lvarName (#2 f), " represented as ",
                     closureToS cl, ":\n"];
                  printSlots ("    ", envToSlots env, printed)
              end) functions
        in  ()
        end
    in
      printGroup grp
    end

  fun dumpOne (dec, syn, grp) = dumpOneTo (TextIO.stdOut, dec, syn, grp)

end

structure Arity :> sig
  datatype arity = One | Fixed of int | Any of CPS.function
  val toString : arity -> string
end = struct
  datatype arity = One | Fixed of int | Any of CPS.function

  fun toString One = "One"
    | toString (Fixed n) = Int.toString n
    | toString (Any _) = "Any"
end


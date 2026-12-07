(* convention.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * The representation convention of closures in a web, or the "interface" of
 * a closure object.
 *)

(* A convention fixes the interface shared by a web. Layout selection later
 * chooses which captured values occupy that interface. *)
structure WebConvention :> sig
  datatype t
    = Boxed of { needscode: bool }
        (* Pass an environment pointer. `needscode` indicates whether a code
         * pointer is included in this environment. *)
    | Spread of { needscode: bool, slots: CPS.cty list }
        (* Pass the environment components individually, with these types.
         * `needscode` indicates whether a code pointer needs to be added. *)
    | FirstOrder
        (* A syntactically known function whose environment is chosen by layout
         * selection; there is no calling convention restrictions. *)
  val stdfun : t
  val stdcnt : int -> t

  val same : t * t -> bool
  val needscode : t -> bool
  val toString : t -> string
end = struct

  structure D = ClosureDecision
  structure W = Web

  datatype t
    = Boxed of { needscode: bool }
    | Spread of { needscode: bool, slots: CPS.cty list }
    | FirstOrder

  val stdfun = Boxed { needscode=true }

  fun stdcnt n = Spread {
    needscode=true,
    slots=List.tabulate (n, fn _ => CPSUtil.BOGt)
  }

  fun bool true = "true"
    | bool false = "false"

  fun needscode (Boxed {needscode=nc}) = nc
    | needscode (Spread {needscode=nc, ...}) = nc
    | needscode FirstOrder = false

  fun toString (Spread {needscode, slots}) =
        concat [
          "Spread {needscode=", bool needscode, ", slots=[",
            String.concatWithMap "," CPSUtil.ctyToString slots,
          "]}"
        ]
    | toString (Boxed {needscode}) =
        concat ["Boxed {needscode=", bool needscode,"}"]
    | toString FirstOrder = "FirstOrder"

  fun isFloatTy (CPS.FLTt _) = true
    | isFloatTy _ = false

  fun isUntaggedIntTy (CPS.NUMt { tag, ... }) = not tag
    | isUntaggedIntTy _ = false

  fun isMLTy ty = not (isFloatTy ty) andalso not (isUntaggedIntTy ty)

  fun sameTy (ty1, ty2) =
    (isMLTy ty1 andalso isMLTy ty2)
    orelse (isFloatTy ty1 andalso isFloatTy ty2)
    orelse (isUntaggedIntTy ty1 andalso isUntaggedIntTy ty2)

  fun same (Boxed { needscode=nc1 }, Boxed { needscode=nc2 }) = nc1 = nc2
    | same (Spread { needscode=nc1, slots=s1 },
            Spread { needscode=nc2, slots=s2 }) =
        nc1 = nc2 andalso ListPair.allEq sameTy (s1, s2)
    | same (FirstOrder, FirstOrder) = false (* can't tell *)
    | same _ = false
end

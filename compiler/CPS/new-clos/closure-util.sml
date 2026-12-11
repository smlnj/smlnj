(* closure-util.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (https://smlnj.org)
 * All rights reserved.
 *)

structure ClosureUtil :> sig
  val DEBUG : (TextIO.outstream -> 'a) -> unit
  val impossible : string * string -> exn
end = struct
  val debugOut = TextIO.stdOut

  fun DEBUG f = if !CLControl.debug then (f debugOut; ()) else ()

  fun impossible (location, message) =
    Fail ("closure: " ^ location ^ ": " ^ message)
end

(* Run with bin/sml config/tests/native-64.sml after rebuilding the system. *)
local
  fun check (label, ok) =
        if ok then () else (TextIO.output (TextIO.stdErr, label ^ " failed\n");
                            OS.Process.exit OS.Process.failure)
  fun overflow f = (f (); false) handle Overflow => true
  val max = valOf Int64.maxInt
  val min = valOf Int64.minInt
  val all = Word64.notb 0w0
  fun same s = s = "123456789"
  val _ = check ("string tail", same (String.concat ["123", "456789"])
                                andalso not (same "123456780"))
  val _ = check ("signed add", overflow (fn () => Int64.+ (max, 1)))
  val _ = check ("signed subtract", overflow (fn () => Int64.- (min, 1)))
  val _ = check ("signed multiply", overflow (fn () => Int64.* (max, 2)))
  val _ = check ("division", Int64.div (~7, 2) = ~4 andalso Int64.mod (~7, 2) = 1)
  val _ = check ("quotient", Int64.quot (~7, 2) = ~3 andalso Int64.rem (~7, 2) = ~1)
  val _ = check ("division overflow", overflow (fn () => Int64.div (min, ~1)))
  val _ = check ("Div", (Int64.div (max, 0); false) handle Div => true)
  val _ = check ("unsigned wrap", Word64.+ (all, 0w1) = 0w0)
  val _ = check ("unsigned widen", Word64.toLargeInt all = 18446744073709551615)
  val _ = check ("signed widen", Word64.toLargeIntX all = ~1)
  val _ = check ("IntInf round trip", Int64.fromLarge (Int64.toLarge min) = min)
  val _ = check ("signed narrow", overflow (fn () => Int32.fromLarge (Int64.toLarge max)))
  val _ = check ("word truncation", Word32.fromLargeInt (Word64.toLargeInt all) = 0wxFFFFFFFF)
  val _ = check ("scalb", Real.fromManExp {man=0.75, exp=3} > 5.99
                          andalso Real.fromManExp {man=0.75, exp=3} < 6.01)
  val _ = check ("empty vector", Vector.length (Vector.fromList []) = 0)

  (* V2 header, maximum stack depth 1, 64-bit words, no saved values.
   * The instructions push the tagged integer 7 and return it.
   *)
  val decode : Word8Vector.vector -> int =
        Unsafe.CInterface.c_function "SMLNJ-RunT" "mkLiterals"
  val _ = check ("V2 literal", decode (Word8Vector.fromList [
        0wx20, 0wx19, 0wx09, 0wx21, 0w0, 0w0, 0w0, 0w1,
        0w0, 0w0, 0w0, 0w64, 0w0, 0w0, 0w0, 0w0, 0w7, 0wxFF]) = 7)
in
  val _ = (print "native-64 tests passed\n"; OS.Process.exit OS.Process.success)
end

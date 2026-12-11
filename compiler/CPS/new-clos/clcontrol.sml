(* clcontrol.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Options for the closure converter
 *)

signature CLCONTROL =
  sig
    val debug : bool ref
    val enable : bool ref
    val showWeb : bool ref
    val showDecision : bool ref
    val warnPath : bool ref
  end

structure CLControl : CLCONTROL = struct
  val priority = [10, 11, 2]
  val obscurity = 6
  val prefix = "cl"

  val registry =
    ControlRegistry.new { help = "new closure converter settings" }

  val _ = BasicControl.nest (prefix, registry, priority)

  val b = ControlUtil.Cvt.bool
  val i = ControlUtil.Cvt.int
  val r = ControlUtil.Cvt.real
  val sl = ControlUtil.Cvt.stringList

  val nextpri = ref 0
  fun new (c, n, h, d) =
    let val r = ref d
        val p = !nextpri
        val ctl =
          Controls.control {
            name = n,
            pri = [p],
            obscurity = obscurity,
            help = h,
            ctl = r
          }
    in  nextpri := p + 1;
        ControlRegistry.register
          registry
          { ctl = Controls.stringControl c ctl,
            envName = SOME (ControlUtil.EnvName.toUpper "CL_" n) };
        r
    end

  val debug = new (b, "debug", "enable closure diagnostics and checks", false)
  val enable = new (b, "enable", "enable new closure converter", true)
  val showWeb = new (b, "show-web", "show call web", false)
  val showDecision = new (b, "show-decision", "show decision", false)
  val warnPath =
      new (b, "warn-path", "emit warning for long access paths", false)
end


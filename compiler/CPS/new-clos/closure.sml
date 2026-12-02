(* closure.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Closure-convert a CPS function guided by a 0-CFA analysis.
 *)

(****************************************************************************
 *
 *  ASSUMPTIONS
 *    (1) Five possible combinations of bindings in the same recursive FIX:
 *          * known functions only,
 *          * escaping functions only,
 *          * known and escaping functions
 *          * one escaping continuation,
 *          * one known continuation.
 *    (2) Continuation functions are never recursive; there is at most ONE
 *        continuation function definition per FIX.
 *    (3) The outermost function is always a non-recursive escaping function.
 *    (4) All variables have unique names.
 *
 ****************************************************************************)

functor CFAClosure(MachSpec : MACH_SPEC) : sig
  val closeCPS : string * CPS.function -> CPS.function
    (* `closeCPS (filename, f)` closure-convert all inner functions in `f`.
     * The input `f` is assumed to be a closed function, representing the
     * module, and all functions after the conversion are closed. *)
end = struct
  structure LCPS = LabelledCPS
  structure DecideConvention = DecideConventionFn(MachSpec)
  structure DecideClosure = DecideClosureFn(MachSpec)
  structure Config = Control.NC
  structure LV = LambdaVar

  (* The main procedure *)
  fun close (source: string, cps: CPS.function): CPS.function =
    let (* Perform ETA-expansion for continuations (currently disabled) *)
        val cps =
          if !Config.etaExpand then EtaConv.expand cps else cps

        (* Calculate a restricted version of escaping functions for backward
         * compatibility.
         * TODO: consider removing this *)
        val (cps, _, _, ekfuns) = FreeClose.freemapClose cps
        val ekfuns    = fn (f: LCPS.function) => ekfuns (#2 f)

        (* Label the CPS IR for flow analysis *)
        val lcps = LabelledCPS.labelF cps

        (* Calculate syntactic information for the IR *)
        val syntactic = SyntacticInfo.calculate lcps

        (* Run 0-CFA *)
        val result = FlowCFA.analyze (syntactic, lcps)

        (* Derive def-use webs (i.e., closure classses) *)
        val web = Web.calculate (result, syntactic)
        val () = if !Config.dumpWeb then Web.dump web else ()

        (* Derive control-flow graphs from the flow analysis *)
        val clusters = ControlFlow.cluster (syntactic, web)
        val graphs = ControlFlow.convert (clusters, syntactic, web)
        val (snum', nfreevars') = FreeAnalysis.analyze (syntactic, graphs)
        val nfreevars' = (fn f =>
          let val {fv, lv, sz, fs, fr} = nfreevars' f
          in  {fv=fv, lv=Option.map LambdaVar.Set.toList lv, sz=sz, fs=fs, fr=fr}
          end
        )

        (* Decide a calling convention for each closure class *)
        val webconv = DecideConvention.decide (syntactic, web, graphs)

        (* Decide a closure layout for each function *)
        val decision =
          DecideClosure.decide (
            lcps, syntactic, web, snum', nfreevars', ekfuns, webconv
          )
        val decision = DecisionOpt.optimize decision
        val () =
          if !Config.dumpDecision then
            ClosureDecision.dump (decision, syntactic)
          else
            ()

        (* Transform the program using the decision *)
        val lcps =
          Transform.transform (lcps, decision, web, syntactic, source)

        (* Convert Labelled CPS back to CPS *)
        val cps = LCPS.unlabelF lcps
        val cps =
          if !Config.instrument then
            Instrumentation.instrument (
              ClosureDecision.toInstrumentInfo decision, cps
            )
          else
            cps
    in  UnRebind.unrebind cps
    end

  fun closeCPS (source, cps) =
    let val () = print "[new"
    in  close (source, cps) before print "] "
    end

end

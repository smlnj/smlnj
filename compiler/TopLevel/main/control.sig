(* control.sig
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (https://smlnj.org)
 * All rights reserved.
 *
 * TODO: split the Control.CG structure into two
 *)

(* CPS Optimization Controls *)
signature CPS_CONTROL =
  sig
    val closureStrategy : int ref
    val mixedClosures : bool ref
    val cpsopt : string list ref		(* list of cpsopt phases *)
    val rounds : int ref
    val betacontract : bool ref
    val eta : bool ref
    val selectopt : bool ref
    val dropargs : bool ref
    val deadvars : bool ref
    val flattenargs : bool ref
    val extraflatten : bool ref
    val switchopt : bool ref
    val handlerfold : bool ref
    val branchfold : bool ref
    val arithopt : bool ref
    val betaexpand : bool ref
    val unroll : bool ref
    val invariant: bool ref
    val lambdaprop: bool ref
    val boxedconstconreps : bool ref
    val sharepath : bool ref
    val staticprof : bool ref
    val unroll_recur : bool ref
    val debugcps : bool ref
    val checkCPS : bool ref
    val bodysize : int ref
    val reducemore : int ref
    val comment : bool ref     (* used in CPS/clos/closure.sml to control debug messages *)
    val knownGen : int ref
    val knownClGen : int ref
    val escapeGen : int ref
    val calleeGen : int ref
    val spillGen : int ref
    val etasplit : bool ref
    val uncurry : bool ref
    val enableVN : bool ref
    val vnCondElim : bool ref
    val vnRecordElim : bool ref
    val vnSelectElim : bool ref
    val vnPrimElim : bool ref
    val ifidiom : bool ref
    val comparefold : bool ref
    val debugLits : bool ref
    val debugRep : bool ref
    val deadup : bool ref
    val printit : bool ref
    val printClusters : bool ref
    val dumpClusters : bool ref
    val debugSpill : bool ref
    val debugSpillInfo : bool ref
  end

(* CFG/LLVM Controls *)
signature CG_CONTROL =
  sig

    val normalizeCFG : bool ref
    val printCFG : bool ref
    val dumpCFG : bool ref
    val verifyLLVM : bool ref

  end

(* general code-generation controls (CPS, CFG, and LLVM) *)
signature CGCONTROL =
  sig

    include CPS_CONTROL
    include CG_CONTROL

  end (* signature CGCONTROL *)

(* main Control structure *)
signature CONTROL =
  sig
    structure Print : PRINTCONTROL
    structure ElabData : ELABDATA_CONTROL  (* ElabData controls *)
    structure Elab : ELAB_CONTROL  (* Elaborator controls *)
    structure MC : MC_CONTROL  (* match compiler controls *)
    structure FLINT : FLINTCONTROL
    structure CG : CGCONTROL
    structure CL : CLCONTROL (* closure-conv controls *)
    val debugging : bool ref
    val eldebugging : bool ref (* EvalLoopF debugging *)
    val pddebugging : bool ref (* PPDec debugging *)
    val printAst : bool ref
    val printAbsyn : bool ref

    include BASIC_CONTROL
    (* provides: val printWarnings : bool ref
     *)
    include PARSER_CONTROL
    (* provides: val primaryPrompt : string ref
		 val secondaryPrompt : string ref
		 val overloadKW : bool ref
		 val lazysml : bool ref
		 val quotation : bool ref
     *)

    val interp : bool ref
       (* turn on interpreter -- defunct *)

    val progressMsgs : bool ref
       (* turn on printing of progress messages at end of major stages in evalloop *)

    val saveLambda : bool ref
    val trackExn : bool ref
    val polyEqWarn : bool ref

    (* these are the same as ElabData.saveLvarNames *)
    val saveit : bool ref
    val saveAbsyn : bool ref
    val saveConvert : bool ref
    val saveCPSopt : bool ref
    val saveClosure : bool ref

    val tdp_instrument : bool ref

  end (* signature CONTROL *)

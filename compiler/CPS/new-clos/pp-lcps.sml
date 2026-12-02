(* pp-lcps.sml
 *
 * COPYRIGHT (c) 2026 The Fellowship of SML/NJ (http://www.smlnj.org)
 * All rights reserved.
 *
 * Print the Labelled CPS IR.
 *)

structure PPLCps : sig
  val printcps : LabelledCPS.function * (string -> unit) -> unit
  val printcps0 : LabelledCPS.function * (LabelledCPS.function -> string) * (string -> unit) -> unit
  val print1 : int * int option -> LabelledCPS.cexp -> string
  val fkToString : CPS.fun_kind -> string
end = struct
  open LabelledCPS
  structure LV = LambdaVar
  structure U = CPSUtil
  structure PP = PPCps

  fun fkToString fk =
      case fk
        of CPS.CONT => "std_cont"
         | CPS.KNOWN => "known"
         | CPS.KNOWN_REC => "known_rec"
         | CPS.KNOWN_CHECK => "known_chk"
         | CPS.KNOWN_TAIL => "known_tail"
         | CPS.KNOWN_CONT => "known_cont"
         | CPS.ESCAPE => "std"
         | CPS.NO_INLINE_INTO => "noinline"

  fun show0 annotate say fuel = let
        val sayt = say o U.ctyToString
        fun sayc (#"\n") = say "\\n"
          | sayc c = say(String.str c)

        fun sayv v = say(PP.value2str v)

        fun sayvlist [v] = sayv v
          | sayvlist nil = ()
          | sayvlist (v::vl) = (sayv v; say ","; sayvlist vl)

        fun sayrk (CPS.RK_RECORD, n) = ()
          | sayrk (CPS.RK_VECTOR, n) = ()
          | sayrk (k, n) = (say (PP.rkToString k); say " "; say (Int.toString n); say ",")

        fun sayfk fk = (say (fkToString fk); say " ")

        fun sayparam ([v],[ct]) = (sayv v; sayt ct)
          | sayparam (nil,nil) = ()
          | sayparam (v::vl,ct::cl) = (sayv v; sayt ct; say ","; sayparam(vl,cl))
          | sayparam _ = ErrorMsg.impossible "sayparam in ppcps.sml"

        fun sayvp (_, v,path) = say(PP.vpathToString(v, path))
        fun saylist f [x] = f x | saylist f nil = ()
          | saylist f (x::r) = (f x; say ","; saylist f r)
        val fuel = ref fuel
        fun indent n = let
              fun space 0 = () | space k = (say " "; space(k-1))
              fun nl() = say "\n"
              fun f' c =
                (case !fuel
                   of NONE => f c
                    | SOME n => if n > 0 then (fuel := SOME (n - 1); f c) else ())
              and f (RECORD(_, k,vl,v,c)) = (
                      space n;
                      case k of CPS.RK_VECTOR => say "#{" | _ => say "{";
                      sayrk(k,length vl);
                      saylist sayvp vl; say "} -> ";
                      sayv(CPS.VAR v);
                      nl(); f' c)
                | f (SELECT(_, i,v,w,t,c)) = (
                      space n; sayv v; say "."; say(Int.toString i); say " -> ";
                       sayv(CPS.VAR w); sayt(t); nl(); f' c)
                | f (OFFSET(_, i,v,w,c)) = (
                      space n; sayv v; say "+"; say(Int.toString i); say " -> ";
                      sayv(CPS.VAR w); nl(); f' c)
                | f (APP(label, w,vl)) = (
                      space n; sayv (CPS.VAR label); say ": "; sayv w; say "("; sayvlist vl; say ")\n")
                | f (FIX(_, bl,c)) = let
                      fun g (f as (fk,v,wl,cl,d)) = (
                              space n; sayfk fk; sayv(CPS.VAR v); say "(";
                              sayparam (map CPS.VAR wl,cl);
                              say ") = ";
                              say (annotate f);
                              say "\n";
                              indent (n+3) d)
                      in
                        app g bl; f' c
                      end
                | f (SWITCH(_,v,c,cl)) = let
                      fun g (i,c::cl) = (
                            space(n+1); say(Int.toString(i:int));
                            say " =>\n"; indent (n+3) c; g(i+1,cl))
                        | g (_,nil) = ()
                      in
                        space n; say "case "; sayv v; say "  [";
                        say(LV.prLvar c);
                        say "] of\n";
                        g(0,cl)
                      end
                | f (LOOKER(_,i,vl,w,t,e)) = (
                      space n; say(PP.lookerToString i); say "("; sayvlist vl;
                      say ") -> "; sayv(CPS.VAR w); sayt(t); nl(); f' e)
                | f (ARITH(_,i,vl,w,t,e)) = (
                      space n; say(PP.arithToString i); say "("; sayvlist vl;
                      say ") -> "; sayv(CPS.VAR w); sayt(t); nl(); f' e)
                | f (PURE(_,i,vl,w,t,e)) = (
                      space n; say(PP.pureToString i); say "("; sayvlist vl;
                      say ") -> "; sayv(CPS.VAR w); sayt(t); nl(); f' e)
                | f (SETTER(_,i,vl,e)) = (
                      space n; say(PP.setterToString i); say "("; sayvlist vl;
                      say ")"; nl(); f' e)
                | f (BRANCH(_,i,vl,c,e1,e2)) = (
                      space n; say "if "; say(PP.branchToString i);
                      say "("; sayvlist vl; say ") [";
                      sayv(CPS.VAR c); say "] then\n";
                      indent (n+3) e1;
                      space n; say "else\n";
                      indent (n+3) e2)
                | f (RCC(_,k,l,p,vl,wtl,e)) = (
                      space n;
                      if k then say "reentrant " else ();
                      if l = "" then () else (say l; say " ");
                      say "rcc("; say(CTypes.protoToString p); say"; "; sayvlist vl; say ") -> ";
                      app (fn (w, t) => (sayv (CPS.VAR w); sayt(t))) wtl;
                      nl(); f' e)
              in
                f'
              end
        in
          indent
        end (* show0 *)

  fun print1 (indent, fuel) e =
    let val buf = ref []
        fun insert s = buf := s :: !buf
        val () = show0 (fn _ => "") insert fuel indent e
    in  String.concat (rev (!buf))
    end

  fun printcps0 ((fk,f,vl,cl,e), annotate, say) = let
        val sayt = say o U.ctyToString
        fun sayv(v) = say(LV.lvarName v)
        fun sayparam ([v],[ct]) = (sayv v; sayt ct)
          | sayparam (nil,nil) = ()
          | sayparam (v::vl,ct::cl) = (sayv v; sayt ct; say ","; sayparam(vl,cl))
          | sayparam _ = ErrorMsg.impossible "sayparam in ppcps.sml 3435"
        in
          case fk
           of CPS.CONT => say "std_cont "
            | CPS.KNOWN => say "known "
            | CPS.KNOWN_REC => say "known_rec "
            | CPS.KNOWN_CHECK => say "known_chk "
            | CPS.KNOWN_TAIL => say "known_tail "
            | CPS.KNOWN_CONT => say "known_cont "
            | CPS.ESCAPE => say "std "
            | CPS.NO_INLINE_INTO => ()
          (* end case *);
          say(LV.lvarName f); say "("; sayparam(vl,cl); say ") =\n";
          show0 annotate say NONE 3 e
        end

  fun printcps (f, say) = printcps0 (f, fn _ => "", say)
end



This directory implements the new CPS closure converter, documented in the
paper *Flow-Analysis-Based Closure Optimization*.

## Source Map

The paper organizes the method as analysis, decisions, and transformation.
The implementation follows the same structure.

- Analyses:
  - `../analysis/cfa.sml`: higher-order 0-CFA (Sec. 4.1).
  - `../analysis/web.sml`: closure classes (def-use webs) (Sec. 4.3).
  - `control-flow.sml`: approximate call graph extraction (Sec. 4.4).
  - `free-analysis.sml`: stage and free-slot demand analysis (Sec. 3.2, 4.4).
- Decisions:
  - `decision.sml`: decision representation (Sec. 6.1).
  - `convention.sml`, `decide-convention.sml`: class conventions and
    spreading arity decisions (Sec. 6.2).
  - `decide-closure.sml`: closure layout, sharing, and reverse linking (Sec. 6).
  - `decision-opt.sml`: post-decision simplification.
- Transformation:
  - `transform.sml`: executes decisions on ordinary CPS (Appendix B).
- Main entry:
  - `closure.sml`

## Compiler Integration

- New converter path: `compiler/CPS/new-clos/` (this directory).
- Baseline old converter: `compiler/CPS/clos/`.
- Selection point: `compiler/CPS/main/cps-comp.sml`.
  - `Control.CL.enable := true`: use new converter.
  - `Control.CL.enable := false`: use old converter.
  - These options can also be controlled from the command line,
    e.g., `sml -Ccl.enable=true`.

## Reading the Implementation

Start with `closure.sml` for the ordering of the passes. Classification changes
function kinds and removes unused bindings before `../analysis/syntactic.sml`
builds the cache. CFA, webs, control flow, and layout selection then describe
that same input program. Transformation executes the decision maps, and
`UnRebind` restores globally unique binding names afterward.

The inline comments describe the implementation's contracts and heuristics.
The paper supplies the broader motivation, but the code also has conservative
cases and implementation choices that do not correspond one-to-one with the
presentation in the paper. In particular, the CFA here is the sparse 0-CFA
used by this converter; it is not the context-sensitive solver from the
m-CFA work.

Use `-Ccl.debug=true` for internal diagnostics and optional checks. Debug
callbacks receive the stream chosen by `ClosureUtil.debugOut`; they do not
own or close that stream. `-Ccl.show-web=true`, `-Ccl.dump-decision=true`, and
`-Ccl.warn-path=true` are independent controls for specific reports.

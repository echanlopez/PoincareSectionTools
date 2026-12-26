(* ::Package:: *)
(* Reconstruction: from a point {u, v} of the projection to a state of the section. The set of real roots and the
   choice of one of them are separate steps, and each has its own reliability.
   References: E. Chan-Lopez, arXiv:2609.16715, for the reconstruction; Dullin and Wittek, J. Phys. A 28 (1995) 7157, for
   the points where the flow is tangent to the section. *)

BeginPackage["EChanLopez`PoincareSectionTools`Core`Reconstruction`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`",
   "EChanLopez`PoincareSectionTools`Core`System`", "EChanLopez`PoincareSectionTools`Core`Fibre`"}];

{reconstruct, liftDerivative, inducedForm, orientedLift, chartData, branchQ, stateAt, defineReconstructionMessages};

Begin["`Private`"];

Options[PoincareInitialState] = {"InitialBranch" -> Automatic, "ReconstructionOptions" -> Automatic};

SetAttributes[defineReconstructionMessages, HoldFirst];
defineReconstructionMessages[head_] := defineMessages[head, {
  "sys" -> "`1` is not a valid PoincareSystem object.",
  "point" -> "`1` must be a pair {u, v} of real numbers.",
  "branch" -> "The value of the option \"InitialBranch\" must be Automatic, \"Forward\", \"Backward\", {\"Forward\", k}, {\"Backward\", k} or \"Legacy\"; `1` was given.",
  "recopt" -> "The value of the option \"ReconstructionOptions\" must be Automatic or a list of rules with keys among `2`; `1` was given.",
  "optx" -> "Unknown option `1` for `2`."}];
defineReconstructionMessages[PoincareInitialState];

branchQ[b_] := MatchQ[b, Automatic | "Forward" | "Backward" | "Legacy" | {"Forward" | "Backward", _Integer?Positive}];

PoincareInitialState[sys_, uv_, opts : OptionsPattern[]] := catchFor[PoincareInitialState, Module[{o, s},
   checkOptions[PoincareInitialState, {opts}];
   o = optionValues[PoincareInitialState, {opts}];
   If[! systemQ[sys], fail["sys", {sys}]];
   If[! realVectorQ[uv, 2], fail["point", {uv}]];
   If[! branchQ[o["InitialBranch"]], fail["branch", {o["InitialBranch"]}]];
   s = withReconstructionOptions[sys, o["ReconstructionOptions"]];
   Join[<|"Type" -> "PoincareInitialState"|>, reconstruct[s, uv, o["InitialBranch"], "All", MachinePrecision],
     <|"Provenance" -> <|"System" -> s["ID"], "ReconstructionOptions" -> s["ReconstructionOptions"]|>|>]]];

(* ---- one root: its state and its two margins ----
   transversality |grad g . X_H| / (|grad g| |X_H|), small where the flow is tangent to the section;
   chart |H_w| / |grad H|, small where {u, v} are not coordinates of the energy surface *)
record[sys_, uv_, r_] := Module[{w = N[r["Value"]], s, rt = runtime[sys], x, g, rate, T},
  s = N[fibreState[sys, uv, w]];
  x = N[rt["Field"] @@ s]; g = N[rt["Gradient"] @@ s];
  rate = x[[sys["Section"]["Index"]]];
  T = If[Norm[x] > 0, Abs[rate]/Norm[x], Missing["Indeterminate"]];
  <|"Value" -> w, "State" -> s, "Multiplicity" -> r["Multiplicity"], "IsolatingInterval" -> r["IsolatingInterval"],
    "Residual" -> Abs[N[rt["Hamiltonian"] @@ s] - N[sys["Energy"]]], "SectionRate" -> rate,
    "TransversalityMargin" -> T, "ChartMargin" -> chartData[sys, s]["Margin"],
    "Branch" -> Which[Norm[x] <= 10^-12 (1 + Norm[s]), "Equilibrium", T <= recOption[sys, "TangencyTolerance"], "Tangent", rate > 0, "Forward", True, "Backward"],
    "SatisfiesCondition" -> conditionQ[sys, s]|>];

$negligible = Missing["NotLifted"];

reconstruct[sys_, uv_, spec_, direction_, prec_] := Module[{fib, rs, recs, sel, legacy},
  fib = fibre[sys, uv];
  rs = fibreRoots[sys, fib];
  recs = Map[record[sys, uv, #] &, rs["Roots"]];
  sel = If[spec === "Legacy", legacySelection[recs, direction], select[sys, recs, rs["Reliability"], spec]];
  <|"Status" -> sel["Status"], "Reliability" -> If[IntegerQ[sel["Selected"]], If[sel["Uniqueness"] === "ExplicitChoice", weakest[{rs["Reliability"], "NumericallyValidated"}], rs["Reliability"]], rs["Reliability"]],
    "ProjectionPoint" -> uv, "InitialBranch" -> spec,
    "State" -> If[IntegerQ[sel["Selected"]], stateAt[sys, uv, fib, rs["Roots"][[sel["Selected"]]]["Value"], prec], $negligible],
    "SectionRate" -> If[IntegerQ[sel["Selected"]], recs[[sel["Selected"], "SectionRate"]], $negligible],
    "Roots" -> Lookup[recs, "Value", {}], "RootReliability" -> rs["Reliability"], "RootMethod" -> rs["Method"], "RootReason" -> rs["Reason"],
    "FibreType" -> fib["Type"], "LiftDomain" -> fib["Domain"], "Candidates" -> recs,
    "CompatibleCandidates" -> sel["Compatible"], "Selected" -> sel["Selected"], "Uniqueness" -> sel["Uniqueness"]|>];

stateAt[sys_, uv_, fib_, w_, prec_] := If[prec === MachinePrecision, N[fibreState[sys, uv, N[w]]],
   N[fibreState[sys, Rationalize[uv, 0], refineRoot[fib, w, prec]], prec]];

select[sys_, recs_, reliability_, spec_] := Module[{branch, k, comp, on, status, pick = Missing["NotSelected"], uniq = Missing["NotApplicable"]},
  (* The section condition also selects the lift: a state that violates it is not a point of the section. With
     Automatic the forward branch is used and, if the condition excludes it, the backward one. *)
  on[b_] := Select[Range[Length[recs]], recs[[#, "Branch"]] === b &];
  {branch, k} = Which[ListQ[spec], spec, spec =!= Automatic, {spec, Automatic},
    sys["SectionCondition"] =!= True && ! AnyTrue[on["Forward"], recs[[#, "SatisfiesCondition"]] &] && AnyTrue[on["Backward"], recs[[#, "SatisfiesCondition"]] &], {"Backward", Automatic},
    True, {"Forward", Automatic}];
  comp = Select[on[branch], recs[[#, "SatisfiesCondition"]] &];
  status = Which[
    reliability === "Undetermined", "UndeterminedRoots",
    recs === {}, If[reliability === "Estimated", "NoRootFound", "OutsideEnergyRegion"],
    comp === {} && AnyTrue[recs, #["Branch"] === "Equilibrium" &], "EquilibriumOnSection",
    comp === {} && on[branch] =!= {}, "NoRootWithCondition",
    k =!= Automatic, If[k <= Length[comp], pick = comp[[k]]; "Lifted", "NoRootWithDirection"],
    Length[comp] == 1, pick = First[comp]; "Lifted",
    Length[comp] >= 2, "AmbiguousLift",
    AnyTrue[recs, #["Branch"] === "Tangent" &], "TangentCrossing",
    True, "NoRootWithDirection"];
  If[status === "Lifted",
    uniq = Which[k =!= Automatic, "ExplicitChoice", True, reliability];
    If[k === Automatic && TrueQ[recOption[sys, "RequireCertifiedUniqueness"]] && ! MemberQ[{"Exact", "IntervalEnclosure"}, reliability],
      status = "UncertifiedUniqueness"; pick = Missing["NotSelected"]]];
  <|"Status" -> status, "Compatible" -> comp, "Selected" -> pick, "Uniqueness" -> uniq|>];

(* the rule of the function published in the Wolfram Function Repository: the smallest positive root, or the first
   root with the requested orientation. It can hide an ambiguity, which is recorded. *)
legacySelection[recs_, direction_] := Module[{w = Lookup[recs, "Value", {}], g = Lookup[recs, "SectionRate", {}], pick, n = Range[Length[recs]]},
  pick = Switch[direction,
    "Positive", SelectFirst[Reverse[n], g[[#]] > 10^-10 &],
    "Negative", SelectFirst[n, g[[#]] < -10^-10 &],
    _, SelectFirst[n, w[[#]] > 0 &]];
  If[MissingQ[pick], Return[<|"Status" -> If[recs === {}, "OutsideEnergyRegion", "NoRootWithDirection"], "Compatible" -> {}, "Selected" -> Missing["NotSelected"], "Uniqueness" -> Missing["NotApplicable"]|>]];
  <|"Status" -> If[Abs[g[[pick]]] <= 10^-10, "TangentCrossing", "Lifted"], "Compatible" -> Select[n, Sign[g[[#]]] == Sign[g[[pick]]] &],
    "Selected" -> If[Abs[g[[pick]]] <= 10^-10, Missing["NotSelected"], pick], "Uniqueness" -> "LegacyRule"|>];

(* lift of {u, v} with the orientation s0, followed by continuity from the value wPrev. The nearest root is accepted
   only if it is closer than half its distance to every other compatible root. *)
orientedLift[sys_, uv_, s0_, wPrev_, prec_ : MachinePrecision] := Module[{fib = fibre[sys, uv], recs, ok, near, w},
  recs = Map[Append[record[sys, uv, #], "Root" -> #["Value"]] &, fibreRoots[sys, fib]["Roots"]];
  If[recs === {}, Return[<|"Status" -> "OutsideEnergyRegion"|>]];
  ok = Select[recs, Sign[#["SectionRate"]] == s0 && #["SatisfiesCondition"] &];
  If[ok === {}, Return[<|"Status" -> "NoRootWithDirection"|>]];
  w = Lookup[ok, "Value"];
  near = Which[Length[ok] == 1, 1, ! NumericQ[wPrev], 0, True,
    With[{i = First[Ordering[Abs[w - wPrev], 1]]}, If[Abs[w[[i]] - wPrev] < Min[Abs[Delete[w, i] - w[[i]]]]/2, i, 0]]];
  If[near == 0, <|"Status" -> "AmbiguousLift"|>, <|"Status" -> "Lifted", "State" -> stateAt[sys, uv, fib, ok[[near, "Root"]], prec], "SectionRate" -> ok[[near, "SectionRate"]]|>]];

(* derivative of the lift on the energy surface: Lambda_u + Lambda_w dw/du and Lambda_v + Lambda_w dw/dv, with
   dw/du = -F_u/F_w. Where the margin of the chart is below "ChartTolerance" the pair {u, v} is not used as a chart. *)
liftDerivative[sys_, s_] := Module[{c = chartData[sys, s]},
  If[! TrueQ[c["Margin"] > recOption[sys, "ChartTolerance"]], Return[Missing["SingularLift"]]];
  N[c["PlaneColumns"] + Outer[Times, c["FreeColumn"], c["LiftGradient"]], Max[MachinePrecision, Precision[s]]]];

(* For a general projection the state is Lambda(u, v, w). With F = H(Lambda), F_w and (F_u, F_v) replace H_w and
   (H_u, H_v), and the margin is |F_w|/(|grad H| |Lambda_w|). *)
chartData[sys_, s_] := Module[{rt = runtime[sys], g, J, fw, fuv, n},
  g = rt["Gradient"] @@ s; J = rt["LiftJacobian"][Sequence @@ (rt["Projection"] @@ s), s[[sys["LiftIndex"]]]];
  fw = g . J[[All, 3]]; fuv = g . J[[All, {1, 2}]]; n = Norm[g] Norm[J[[All, 3]]];
  <|"Fw" -> fw, "Fuv" -> fuv, "Margin" -> If[n > 0, N[Abs[fw]/n], Missing["Indeterminate"]], "LiftGradient" -> If[fw != 0, -fuv/fw, Missing["SingularChart"]],
    "PlaneColumns" -> J[[All, {1, 2}]], "FreeColumn" -> J[[All, 3]]|>];

(* induced symplectic form in the coordinates {u, v}: L^T J L *)
inducedForm[sys_, L_] := With[{J = runtime[sys]["J"]}, If[MissingQ[J] || MissingQ[L], Missing["NotAvailable"], Transpose[L] . J . L]];

End[];
EndPackage[];

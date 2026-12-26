(* ::Package:: *)
(* Reconstruction: from a point {u, v} of the projection to a state of the section. The set of real roots and the
   choice of one of them are separate steps, and each has its own reliability.
   References: E. Chan-Lopez, arXiv:2609.16715, for the reconstruction; Dullin and Wittek, J. Phys. A 28 (1995) 7157, for
   the points where the flow is tangent to the section. *)

BeginPackage["EChanLopez`PoincareSectionTools`Core`Reconstruction`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`",
   "EChanLopez`PoincareSectionTools`Core`System`", "EChanLopez`PoincareSectionTools`Core`Fibre`"}];

{reconstruct, liftDerivative, inducedForm, orientedLift, branchQ, stateAt, defineReconstructionMessages};

Begin["`Private`"];

Options[PoincareInitialState] = {"InitialBranch" -> "Forward", "ReconstructionOptions" -> Automatic};

SetAttributes[defineReconstructionMessages, HoldFirst];
defineReconstructionMessages[head_] := defineMessages[head, {
  "sys" -> "`1` is not a valid PoincareSystem object.",
  "point" -> "`1` must be a pair {u, v} of real numbers.",
  "branch" -> "The value of the option \"InitialBranch\" must be \"Forward\", \"Backward\", {\"Forward\", k}, {\"Backward\", k} or \"Legacy\"; `1` was given.",
  "recopt" -> "The value of the option \"ReconstructionOptions\" must be Automatic or a list of rules with keys among `2`; `1` was given.",
  "optx" -> "Unknown option `1` for `2`."}];
defineReconstructionMessages[PoincareInitialState];

branchQ[b_] := MatchQ[b, "Forward" | "Backward" | "Legacy" | {"Forward" | "Backward", _Integer?Positive}];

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
record[sys_, uv_, r_] := Module[{w = N[r["Value"]], s, rt = runtime[sys], x, g, rate, T, C},
  s = N[fibreState[sys, uv, w]];
  x = N[rt["Field"] @@ s]; g = N[rt["Gradient"] @@ s];
  rate = x[[sys["Section"]["Index"]]];
  T = If[Norm[x] > 0, Abs[rate]/Norm[x], Missing["Indeterminate"]];
  C = If[Norm[g] > 0, Abs[g[[sys["LiftIndex"]]]]/Norm[g], Missing["Indeterminate"]];
  <|"Value" -> w, "State" -> s, "Multiplicity" -> r["Multiplicity"], "IsolatingInterval" -> r["IsolatingInterval"],
    "Residual" -> Abs[N[rt["Hamiltonian"] @@ s] - N[sys["Energy"]]], "SectionRate" -> rate,
    "TransversalityMargin" -> T, "ChartMargin" -> C,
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

select[sys_, recs_, reliability_, spec_] := Module[{branch, k, comp, status, pick = Missing["NotSelected"], uniq = Missing["NotApplicable"]},
  {branch, k} = If[ListQ[spec], spec, {spec, Automatic}];
  comp = Flatten[Position[recs, _?(#["Branch"] === branch &), {1}, Heads -> False]];
  status = Which[
    reliability === "Undetermined", "UndeterminedRoots",
    recs === {}, If[reliability === "Estimated", "NoRootFound", "OutsideEnergyRegion"],
    comp === {} && AnyTrue[recs, #["Branch"] === "Equilibrium" &], "EquilibriumOnSection",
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

(* derivative of the lift: the columns are e_u + (dw/du) e_w and e_v + (dw/dv) e_w with dw/du = -H_u/H_w. Where
   |H_w| <= "ChartTolerance" |grad H| the pair {u, v} is not used as a chart. *)
liftDerivative[sys_, s_] := Module[{g = runtime[sys]["Gradient"] @@ s, iu, iv, iw = sys["LiftIndex"], L},
  {iu, iv} = sys["Projection"];
  If[Abs[g[[iw]]] <= recOption[sys, "ChartTolerance"] Norm[g], Return[Missing["SingularLift"]]];
  L = ConstantArray[0, {4, 2}];
  L[[iu, 1]] = 1; L[[iv, 2]] = 1; L[[iw, 1]] = -g[[iu]]/g[[iw]]; L[[iw, 2]] = -g[[iv]]/g[[iw]];
  N[L, Max[MachinePrecision, Precision[s]]]];

(* induced symplectic form in the coordinates {u, v}: L^T J L *)
inducedForm[sys_, L_] := With[{J = runtime[sys]["J"]}, If[MissingQ[J] || MissingQ[L], Missing["NotAvailable"], Transpose[L] . J . L]];

End[];
EndPackage[];

(* ::Package:: *)
(* Diagnostics: what is known about the reconstruction of one point. Tangency of the flow (section rate 0) and
   singularity of the chart (H_w = 0) are decided separately; they coincide only when the lift variable is the
   canonical partner of the section variable. *)

BeginPackage["EChanLopez`PoincareSectionTools`Geometry`Diagnostics`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`",
   "EChanLopez`PoincareSectionTools`Core`Fibre`", "EChanLopez`PoincareSectionTools`Core`Reconstruction`", "EChanLopez`PoincareSectionTools`Core`OrbitData`",
   "EChanLopez`PoincareSectionTools`Geometry`AdmissibleRegion`"}];

{fibreExtrema};

Begin["`Private`"];

Options[PoincareReconstructionDiagnostics] = {"InitialBranch" -> "Forward", "FoldAsymptoticTolerance" -> 0.1};
Options[PoincareInducedSymplecticForm] = {"InitialBranch" -> "Forward"};
Scan[(defineObjectMessages[#]; defineReconstructionMessages[#]) &, {PoincareReconstructionDiagnostics, PoincareInducedSymplecticForm}];
defineMessages[PoincareInducedSymplecticForm, {"state" -> "`1` must be a point {u, v} or a state of four real numbers."}];

PoincareReconstructionDiagnostics[orbit : _PoincareOrbitData | {__PoincareOrbitData}, opts : OptionsPattern[]] := forOrbits[PoincareReconstructionDiagnostics, None, orbit, ofOrbit[{opts}]];
PoincareReconstructionDiagnostics[sys_, orbit : _PoincareOrbitData | {__PoincareOrbitData}, opts : OptionsPattern[]] := forOrbits[PoincareReconstructionDiagnostics, sys, orbit, ofOrbit[{opts}]];
PoincareReconstructionDiagnostics[sys_, uv_, opts : OptionsPattern[]] := catchFor[PoincareReconstructionDiagnostics,
   If[! systemQ[sys], fail["sys", {Short[sys]}]];
   If[! realVectorQ[uv, 2], fail["point", {uv}]];
   diagnose[sys, uv, settings[PoincareReconstructionDiagnostics, {opts}]]];
settings[head_, opts_] := Module[{o}, checkOptions[head, opts]; o = optionValues[head, opts];
  If[! branchQ[o["InitialBranch"]], fail["branch", {o["InitialBranch"]}]];
  If[KeyExistsQ[o, "FoldAsymptoticTolerance"], require[realQ[o["FoldAsymptoticTolerance"]] && o["FoldAsymptoticTolerance"] > 0, "FoldAsymptoticTolerance", o["FoldAsymptoticTolerance"]]];
  o];
(* an orbit is diagnosed on the branch on which it started *)
ofOrbit[opts_][orbit_] := With[{seed = orbit["Seed"]}, diagnose[orbit["System"], seed["ProjectionPoint"], settings[PoincareReconstructionDiagnostics, Join[{"InitialBranch" -> seed["InitialBranch"]}, opts]]]];

diagnose[sys_, uv_, o_] := Module[{r, recs, pick, state, fib, ext, trans, chart, fold, sym, ph},
  r = reconstruct[sys, uv, o["InitialBranch"], "All", MachinePrecision];
  recs = r["Candidates"]; fib = fibre[sys, uv]; ext = fibreExtrema[sys, fib];
  pick = Which[IntegerQ[r["Selected"]], recs[[r["Selected"]]], r["Status"] === "TangentCrossing", SelectFirst[recs, #["Branch"] === "Tangent" &, Missing["NotLifted"]], True, Missing["NotLifted"]];
  If[MissingQ[pick], trans = chart = sym = Missing["NotLifted"],
    state = pick["State"];
    trans = <|"SectionRate" -> pick["SectionRate"], "Margin" -> pick["TransversalityMargin"], "Tolerance" -> recOption[sys, "TangencyTolerance"], "FlowTangency" -> TrueQ[pick["TransversalityMargin"] <= recOption[sys, "TangencyTolerance"]]|>;
    chart = chartGroup[sys, state]; sym = symplecticGroup[sys, state, pick["SectionRate"]]];
  fold = foldGroup[sys, fib, ext, r["Roots"], o["FoldAsymptoticTolerance"]];
  ph = Pick[{"FlowTangency", "ChartSingularity", "NearDiscriminant"}, {AssociationQ[trans] && trans["FlowTangency"], AssociationQ[chart] && chart["ChartSingularity"], TrueQ[fold["NearDiscriminant"]]}];
  <|"Type" -> "PoincareReconstructionDiagnostics", "Status" -> r["Status"], "Reliability" -> r["Reliability"], "ProjectionPoint" -> uv, "Reconstruction" -> r, "Transversality" -> trans, "Chart" -> chart,
    "FibreEnergy" -> energyGroup[sys, uv, ext], "Fold" -> fold, "Symplectic" -> sym, "Phenomena" -> ph, "Provenance" -> <|"System" -> sys["ID"], "Options" -> o|>|>];

(* ---- least and greatest value of the energy on the fibre ---- *)
fibreExtrema[sys_, fib_] := Switch[fib["Type"],
  "Polynomial", polynomialExtrema[{{fib["Expression"], True}}, fib["Domain"], sys["Energy"]],
  "PiecewisePolynomial", polynomialExtrema[fib["Pieces"], fib["Domain"], sys["Energy"]],
  _, If[fibreModel[sys]["Class"] === "ConvexCoercive",
    With[{m = convexMinimum[sys, N[fib["BasePoint"][[1]]], N[fib["BasePoint"][[2]]]]}, extrema["Attained", m[[2]] + sys["Energy"], m[[1]], "Critical", Infinity, "NumericallyValidated"]],
    estimatedExtrema[fib, sys["Energy"]]]];
extrema[status_, least_, at_, type_, greatest_, rel_] := <|"LeastEnergyStatus" -> status, "LeastEnergy" -> N[least], "Minimizer" -> N[at], "MinimizerType" -> type, "GreatestEnergy" -> N[greatest], "Reliability" -> rel|>;

polynomialExtrema[pieces_, {a_, b_}, e_] := Module[{cand = {}, lims = {}, best},
  Scan[Function[pc, Module[{p = pc[[1]], cond, iv, d},
     cond = Reduce[pc[[2]] && a < W < b, W, Reals];
     If[cond =!= False,
       iv = Map[ends, If[Head[cond] === Or, List @@ cond, {cond}]];
       cand = Join[cand, Map[{p /. W -> #, #, "Critical"} &, W /. Solve[D[p, W] == 0 && cond, W, Reals] /. W -> Nothing], Map[{p /. W -> #, #, "End"} &, Select[Flatten[iv], NumericQ]]];
       d = Exponent[p, W];
       If[d > 0, If[MemberQ[Flatten[iv], Infinity], AppendTo[lims, Sign[Coefficient[p, W, d]]]]; If[MemberQ[Flatten[iv], -Infinity], AppendTo[lims, (-1)^d Sign[Coefficient[p, W, d]]]]]]]], pieces];
  If[MemberQ[lims, -1], Return[extrema["MinusInfinity", -Infinity, Missing["NotAvailable"], Missing["NotAvailable"], If[MemberQ[lims, 1], Infinity, Max[N[cand[[All, 1]], 30]] + e], "Exact"]]];
  If[cand === {}, Return[extrema["Undetermined", Missing["NotAvailable"], Missing["NotAvailable"], Missing["NotAvailable"], Missing["NotAvailable"], "Undetermined"]]];
  (* at equal values a critical point is preferred to the end of a piece *)
  best = First[SortBy[cand, {N[#[[1]], 30] &, #[[3]] =!= "Critical" &}]];
  extrema["Attained", best[[1]] + e, best[[2]], best[[3]], If[MemberQ[lims, 1], Infinity, Max[N[cand[[All, 1]], 30]] + e], "Exact"]];
ends[True] := {-Infinity, Infinity};
ends[c_] := With[{x = Reduce[c, W, Reals]}, Switch[x,
    _Inequality, {x[[1]], x[[5]]}, (Less | LessEqual)[_, W, _], {x[[1]], x[[3]]}, (Less | LessEqual)[W, _], {-Infinity, x[[2]]}, (Greater | GreaterEqual)[W, _], {x[[2]], Infinity}, W == _, {x[[2]], x[[2]]}, _, {-Infinity, Infinity}]];

estimatedExtrema[fib_, e_] := Module[{f = fib["Expression"], a, b, seeds, r},
  {a, b} = fib["Domain"];
  seeds = Subdivide[N[Max[a, -10]], N[Min[b, 10]], 20][[2 ;; -2]];
  (* seeds from which the minimization fails are not used *)
  r = Quiet[Map[Check[With[{s = FindMinimum[f, Evaluate[{W, #}]]}, {s[[1]], W /. s[[2]], "Critical"}], Nothing] &, seeds]];
  r = Join[Select[r, realQ[#[[1]]] && a <= #[[2]] <= b &], Select[Map[{Quiet[N[f /. W -> #]], #, "End"} &, Select[{a, b}, NumericQ]], realQ[#[[1]]] &]];
  If[r === {}, extrema["Undetermined", Missing["NotAvailable"], Missing["NotAvailable"], Missing["NotAvailable"], Missing["NotAvailable"], "Undetermined"],
    With[{m = First[SortBy[r, First]]}, extrema["Estimated", m[[1]] + e, m[[2]], m[[3]], Missing["NotAvailable"], "Estimated"]]]];

energyGroup[sys_, uv_, ext_] := With[{l = ext["LeastEnergy"], e = N[sys["Energy"]]}, Join[ext, <|
    "EnergyGap" -> Which[NumericQ[l], e - l, l === -Infinity, Infinity, True, Missing["NotAvailable"]],
    "EnergyDeficit" -> Which[NumericQ[l], Max[0., l - e], l === -Infinity, 0., True, Missing["NotAvailable"]],
    "Admissibility" -> pointAdmissibility[sys, uv]["Status"]|>]];

(* margin |H_w|/|grad H| of the chart and size |(H_u, H_v)|/|H_w| of the gradient of the lift *)
chartGroup[sys_, s_] := Module[{g = N[runtime[sys]["Gradient"] @@ s], hw, huv},
  hw = g[[sys["LiftIndex"]]]; huv = g[[sys["Projection"]]];
  With[{m = If[Norm[g] > 0, Abs[hw]/Norm[g], Missing["Indeterminate"]]}, <|"Margin" -> m, "LiftGradient" -> If[hw != 0, -huv/hw, Missing["SingularChart"]], "Conditioning" -> If[hw != 0, Norm[huv]/Abs[hw], Infinity],
    "Tolerance" -> recOption[sys, "ChartTolerance"], "ChartSingularity" -> TrueQ[m <= recOption[sys, "ChartTolerance"]]|>]];

(* Near a nondegenerate minimum m of the fibre, with D = E - least energy, the roots are m +- Sqrt[2 D/h''] + O(D) and
   the slopes +- Sqrt[2 h'' D] + O(D): arXiv:2609.16715, Corollary 7.5. The expansion is exact for quadratic fibres; for
   others it is given only if the next terms are below the tolerance. *)
foldGroup[sys_, fib_, ext_, roots_, tol_] := Module[{m = ext["Minimizer"], f = fib["Expression"], gap, d2, d3, d4, why = {}, s, ratio, quad, status, up, down, none = Missing["NotApplicable"], out},
  out[a_] := Join[<|"Status" -> "NotApplicable", "Reasons" -> why, "Midpoint" -> m, "EnergyGap" -> gap, "Curvature" -> none, "AsymptoticRatio" -> none, "HalfSeparation" -> none, "Slope" -> none, "ObservedHalfSeparations" -> none, "NearDiscriminant" -> False|>, a];
  If[! NumericQ[m], gap = none; why = {"NoFiniteMinimum"}; Return[out[<||>]]];
  gap = N[sys["Energy"]] - ext["LeastEnergy"];
  {d2, d3, d4} = Table[Quiet[N[D[f, {W, k}] /. W -> m]], {k, 2, 4}];
  If[ext["MinimizerType"] =!= "Critical", AppendTo[why, "MinimumAtDomainEnd"]];
  If[! (realQ[d2] && d2 > 10^-12 (1 + Abs[d3] + Abs[d4])), AppendTo[why, "DegenerateMinimum"]];
  Which[Abs[gap] <= 10^-15 (1 + Abs[N[sys["Energy"]]]), AppendTo[why, "OnDiscriminant"], gap < 0, AppendTo[why, "OutsideAdmissibleRegion"]];
  If[why =!= {}, Return[out[<|"NearDiscriminant" -> MemberQ[why, "OnDiscriminant"]|>]]];
  quad = fib["Type"] === "Polynomial" && Exponent[f, W] == 2;
  s = Sqrt[2 gap/d2];
  ratio = If[quad, 0., Abs[d3] s/(6 d2) + Abs[d4] s^2/(24 d2)];
  status = Which[quad, "Exact", ratio <= tol, "Asymptotic", True, "OutsideAsymptoticRange"];
  up = SelectFirst[Sort[roots], # > m &, Missing["NotFound"]]; down = SelectFirst[Reverse[Sort[roots]], # < m &, Missing["NotFound"]];
  out[<|"Status" -> status, "Curvature" -> d2, "AsymptoticRatio" -> ratio, "HalfSeparation" -> If[status === "OutsideAsymptoticRange", Missing[status], s], "Slope" -> If[status === "OutsideAsymptoticRange", Missing[status], Sqrt[2 d2 gap]],
    "ObservedHalfSeparations" -> {If[NumericQ[up], up - m, up], If[NumericQ[down], m - down, down]}, "NearDiscriminant" -> TrueQ[2 s <= recOption[sys, "DiscriminantTolerance"] (1 + Abs[m])]|>]];

(* the density of the induced form equals sigma (section rate)/H_w; the sign sigma follows from the symplectic matrix *)
identitySign[sys_] := Module[{J = runtime[sys]["J"], c = sys["Section"]["Index"], q, u, v, w = sys["LiftIndex"]},
  If[MissingQ[J], Return[Missing["NotHamiltonian"]]];
  q = First[Flatten[Position[J[[c]], _?(# != 0 &), {1}, Heads -> False]]]; {u, v} = sys["Projection"];
  Which[w == q, J[[u, v]], u == q, -J[[w, v]], True, -J[[u, w]]]/J[[c, q]]];
symplecticGroup[sys_, s_, rate_] := Module[{form = inducedForm[sys, liftDerivative[sys, s]], sg = identitySign[sys], hw = N[runtime[sys]["Gradient"] @@ s][[sys["LiftIndex"]]], rho, pred},
  rho = If[MatrixQ[form], form[[1, 2]], Missing["SingularChart"]];
  pred = If[NumericQ[sg] && hw != 0, sg rate/hw, Missing["NotApplicable"]];
  <|"Form" -> form, "Density" -> rho, "IdentitySign" -> sg, "PredictedDensity" -> pred, "IdentityResidual" -> If[NumericQ[rho] && NumericQ[pred], Abs[rho - pred]/Max[Abs[rho], Abs[pred], 10^-300], Missing["NotApplicable"]]|>];

PoincareInducedSymplecticForm[sys_, p_, opts : OptionsPattern[]] := catchFor[PoincareInducedSymplecticForm, Module[{o = settings[PoincareInducedSymplecticForm, {opts}], s, r, g},
   If[! systemQ[sys], fail["sys", {Short[sys]}]];
   Which[realVectorQ[p, 4], s = p; r = <|"Status" -> "State", "Reliability" -> "NumericallyValidated"|>,
     realVectorQ[p, 2], r = reconstruct[sys, p, o["InitialBranch"], "All", MachinePrecision]; s = r["State"],
     True, fail["state", {p}]];
   g = If[VectorQ[s, NumberQ], symplecticGroup[sys, s, N[runtime[sys]["Rate"] @@ s]], AssociationMap[Missing["NotLifted"] &, {"Form", "Density", "IdentitySign", "PredictedDensity", "IdentityResidual"}]];
   Join[<|"Type" -> "PoincareInducedSymplecticForm", "Status" -> If[MatrixQ[g["Form"]], "Computed", If[r["Status"] === "State" || r["Status"] === "Lifted", "SingularChart", r["Status"]]], "Reliability" -> r["Reliability"], "State" -> s|>, g, <|"Provenance" -> <|"System" -> sys["ID"], "Options" -> o|>|>]]];

End[];
EndPackage[];

(* ::Package:: *)
(* AdmissibleRegion: the points {u, v} that lift to the energy surface. A point is admissible when its fibre has a real
   root in the lift domain. For one point the root solver of the core decides; on a grid the decision is numerical.
   For coercive fibres with one well the region is {least energy <= E}: E. Chan-Lopez, arXiv:2609.16715, Lemma 3.1. *)

BeginPackage["EChanLopez`PoincareSectionTools`Geometry`AdmissibleRegion`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`",
   "EChanLopez`PoincareSectionTools`Core`Fibre`", "EChanLopez`PoincareSectionTools`Core`OrbitData`"}];

{admissibility, admissibilityGrid, admissibleRegion, projectionRange, convexMinimum, pointAdmissibility};

Begin["`Private`"];

Options[PoincareAdmissibleRegion] = {"GridPoints" -> Automatic};
defineObjectMessages[PoincareAdmissibleRegion];

PoincareAdmissibleRegion[sys_, opts : OptionsPattern[]] := catchFor[PoincareAdmissibleRegion, Module[{o},
   checkOptions[PoincareAdmissibleRegion, {opts}]; o = optionValues[PoincareAdmissibleRegion, {opts}];
   If[! systemQ[sys], fail["sys", {Short[sys]}]];
   require[o["GridPoints"] === Automatic || (IntegerQ[o["GridPoints"]] && o["GridPoints"] >= 16), "GridPoints", o["GridPoints"]];
   Append[admissibleRegion[sys, o["GridPoints"]], "Provenance" -> <|"System" -> sys["ID"], "Options" -> o|>]]];
PoincareAdmissibleRegion[sys_, uv_List, OptionsPattern[]] := catchFor[PoincareAdmissibleRegion,
   If[! systemQ[sys], fail["sys", {Short[sys]}]];
   If[! realVectorQ[uv, 2], fail["point", {uv}]];
   Join[<|"Type" -> "PoincareAdmissibility"|>, pointAdmissibility[sys, uv], <|"Provenance" -> <|"System" -> sys["ID"]|>|>]];

(* one point: a root that was found and checked shows that the point is admissible; that no root was found shows
   nothing unless the solver can prove the absence *)
pointAdmissibility[sys_, uv_] := Module[{r = fibreRoots[sys, fibre[sys, uv]], n},
  n = Length[r["Roots"]];
  <|"Status" -> Which[r["Reliability"] === "Undetermined" && n == 0, "Undetermined", n > 0, "Admissible", r["Reliability"] === "Estimated", "Undetermined", True, "Inadmissible"],
    "Reliability" -> Which[MemberQ[{"Estimated", "Undetermined"}, r["Reliability"]], If[n > 0, "NumericallyValidated", "Undetermined"], True, r["Reliability"]],
    "ProjectionPoint" -> uv, "RootCount" -> n|>];

(* ---- numerical decision: 1 admissible, 0 not admissible, -1 undetermined ---- *)
base = {\[FormalU], \[FormalV]};
$numeric = <||>;
numericModel[sys_] := bounded[$numeric, sys["ID"], 64, Module[{m = fibreModel[sys], f, c},
   f = m["Expression"];
   <|"Class" -> m["Class"], "Domain" -> liftDomain[sys], "Expression" -> f,
     "F" -> function3[N[f]], "DF" -> function3[N[D[f, W]]],
     "Coefficients" -> If[PolynomialQ[f, W], c = CoefficientList[f, W]; function2[N[c]], None],
     "Quadratic" -> (PolynomialQ[f, W] && Exponent[f, W] == 2 && liftDomain[sys] === {-Infinity, Infinity}),
     "Margin" -> If[m["Class"] === "CoerciveQuadratic", function2[N[c[[1]] - c[[2]]^2/(4 c[[3]])]], None]|>]];
function3[e_] := With[{b = e /. {\[FormalU] -> #1, \[FormalV] -> #2, W -> #3}}, Function[b]];
function2[e_] := With[{b = e /. {\[FormalU] -> #1, \[FormalV] -> #2}}, Function[b]];

(* minimum over the fibre of a strictly convex coercive function, by bisection of its derivative; elementwise on arrays *)
convexMinimum[sys_, u_, v_] := Module[{n = numericModel[sys], a = -1. + 0. u, b = 1. + 0. u, m, s},
  Do[a = a (1 + UnitStep[n["DF"][u, v, a]]); b = b (1 + UnitStep[-n["DF"][u, v, b]]), {60}];
  Do[m = (a + b)/2; s = UnitStep[n["DF"][u, v, m]]; b = s m + (1 - s) b; a = s a + (1 - s) m, {80}];
  m = (a + b)/2;
  {m, n["F"][u, v, m]}];

sign[x_] := If[realQ[x], If[x <= 0, 1, 0], -1];

(* a0 + a1 w + a2 w^2 has a real zero *)
quadratic[a0_, a1_, a2_] := Which[! AllTrue[{a0, a1, a2}, realQ], -1, a2 == 0, Boole[a1 != 0 || a0 == 0], True, UnitStep[a1^2 - 4 a2 a0]];

admissibility[sys_, {u_, v_}] := Module[{n = numericModel[sys], r},
  If[n["Quadratic"] && n["Class"] =!= "CoerciveQuadratic", Return[quadratic @@ n["Coefficients"][u, v]]];
  Switch[n["Class"],
    "OddDegree", 1,
    "CoerciveQuadratic", sign[n["Margin"][u, v]],
    "ConvexCoercive", sign[convexMinimum[sys, N[u], N[v]][[2]]],
    "General", general[n["Expression"] /. Thread[base -> {u, v}], n["Domain"]],
    _, r = polynomialRange[n["Coefficients"][u, v], n["Domain"]]; If[r === $Failed, -1, Boole[r[[1]] <= 0 <= r[[2]]]]]];

(* range of a polynomial over an interval: critical points, finite ends and behaviour at infinity *)
polynomialRange[c0_, {a_, b_}] := Module[{c = c0, d, crit, vals, w, p, inf},
  If[! VectorQ[c, realQ], Return[$Failed]];
  While[Length[c] > 1 && Last[c] == 0, c = Most[c]];
  d = Length[c] - 1;
  If[d == 0, Return[{c[[1]], c[[1]]}]];
  p = Expand[c . w^Range[0, d]];
  crit = If[d >= 2, Select[w /. NSolve[D[p, w] == 0, w, Reals], realQ[#] && a <= # <= b &], {}];
  vals = Map[p /. w -> # &, Join[crit, Select[{a, b}, NumericQ]]];
  inf = Join[If[b === Infinity, {Sign[Last[c]]}, {}], If[a === -Infinity, {(-1)^d Sign[Last[c]]}, {}]];
  {If[MemberQ[inf, -1 | -1.], -Infinity, Min[vals]], If[MemberQ[inf, 1 | 1.], Infinity, Max[vals]]}];

(* Any other fibre. A change of sign between two points shows a root only if the function is real and continuous between
   them, which a valid enclosure guarantees; 1/w changes sign and has no root. *)
general[f_, {a_, b_}] := Module[{s, vals, k, r},
  s = Subdivide[N[Max[a, -10]], N[Min[b, 10]], 200];
  vals = Map[With[{y = Quiet[N[f /. W -> #]]}, If[realQ[y], y, None]] &, s];
  k = Select[Range[200], vals[[#]] =!= None && vals[[# + 1]] =!= None && vals[[#]] vals[[# + 1]] <= 0 &];
  If[AnyTrue[k, enclosure[f, Interval[s[[{#, # + 1}]]]] =!= $Failed &], Return[1]];
  If[a === -Infinity || b === Infinity, Return[-1]];
  r = enclosedRoots[f, {a, b}, 20];
  Which[r["Roots"] =!= {}, 1, r["Reliability"] === "IntervalEnclosure", 0, True, -1]];

(* a point of the grid can lie on a singularity of the Hamiltonian; it is counted as undetermined, so the message says nothing new *)
admissibilityGrid[a__] := Quiet[gridDecision[a], {Power::infy, Infinity::indet}];
gridDecision[sys_, {{u1_, u2_}, {v1_, v2_}}, k_] := Module[{n = numericModel[sys], us = Subdivide[N[u1], N[u2], k - 1], vs = Subdivide[N[v1], N[v2], k - 1], U, V},
  U = ConstantArray[us, k]; V = Transpose[ConstantArray[vs, k]];
  If[n["Quadratic"] && n["Class"] =!= "CoerciveQuadratic", Return[With[{c = Map[# + 0. U &, n["Coefficients"][U, V]]}, MapThread[quadratic, c, 2]]]];
  Switch[n["Class"],
    "OddDegree", ConstantArray[1, {k, k}],
    "ConvexCoercive", Map[sign, convexMinimum[sys, U, V][[2]], {2}],
    (* the margin can be constant in one variable *)
    "CoerciveQuadratic", Map[sign, n["Margin"][U, V] + 0. U, {2}],
    _, Table[admissibility[sys, {u, v}], {v, vs}, {u, us}]]];

(* ---- the region ----
   Windows of half-width 1/2, 1, 2, ... are classified on a grid. A component that does not touch the border is
   bounded. The search stops three doublings after the last new bounded component. *)
$regions = <||>;
admissibleRegion[sys_, grid_ : Automatic] := bounded[$regions, {sys["ID"], grid}, 64, computeRegion[sys, grid]];

computeRegion[sys_, grid_] := Module[{cls = numericModel[sys]["Class"], per = periodsOf[sys], window, n, res, R = 0.5, g, comps, boxes = {}, since = 0, touching, any = False, count = 0, box, range, fine, out},
  {n, res} = If[grid === Automatic, {96, 160}, {grid, Ceiling[5 grid/3]}];
  out[status_, rel_, a_] := Join[<|"Type" -> "PoincareAdmissibleRegion", "Status" -> status, "Reliability" -> rel, "Bounded" -> Missing["Unknown"], "Components" -> Missing["Unknown"],
     "ComponentBoxes" -> {}, "Range" -> Missing["NotAvailable"], "UndeterminedFraction" -> 0., "FibreClass" -> cls, "BoxUncertainty" -> Missing["NotAvailable"], "SearchRadius" -> R|>, a];
  If[cls === "OddDegree", Return[out["EveryPoint", "Exact", <|"Bounded" -> False, "Components" -> 1, "SearchRadius" -> Infinity|>]]];
  (* a periodic coordinate has a fixed window of one period, and its ends are not a border *)
  window[r_] := Map[If[# === None, {-r, r}, {-#, #}/2.] &, per];
  While[True,
    g = admissibilityGrid[sys, window[R], n]; count++;
    any = any || MemberQ[g, 1, 2];
    comps = MorphologicalComponents[UnitStep[g - 1], CornerNeighbors -> True];
    touching = False;
    Do[box = componentBox[comps, k, window[R], n, per];
      If[box[[2]], touching = True, If[! AnyTrue[boxes, overlapQ[#, box[[1]], 4 (window[R][[All, 2]] - window[R][[All, 1]])/n] &], AppendTo[boxes, box[[1]]]; since = -1]], {k, Max[comps, 0]}];
    If[boxes =!= {}, since++];
    If[since >= 3 || R >= 1024, Break[]];
    R = 2 R];
  If[! any, Return[out["NoPointFound", "Estimated", <|"Components" -> 0, "UndeterminedFraction" -> N[Count[g, -1, 2]/n^2]|>]]];
  If[boxes === {}, Return[out["Unbounded", "Estimated", <|"Bounded" -> False, "UndeterminedFraction" -> N[Count[g, -1, 2]/n^2]|>]]];
  range = Map[{#[[1]] - 0.08 (#[[2]] - #[[1]]), #[[2]] + 0.08 (#[[2]] - #[[1]])} &, {MinMax[boxes[[All, 1]]], MinMax[boxes[[All, 2]]]}];
  range = MapThread[If[#2 === None, #1, {Max[#1[[1]], -#2/2.], Min[#1[[2]], #2/2.]}] &, {range, per}];
  fine = admissibilityGrid[sys, range, res];
  comps = MorphologicalComponents[UnitStep[fine - 1], CornerNeighbors -> True];
  out["BoundedComponents", "Estimated", <|"Bounded" -> ! touching, "Components" -> Max[comps], "ComponentBoxes" -> Table[componentBox[comps, k, range, res, per][[1]], {k, Max[comps]}],
    "Range" -> range, "UndeterminedFraction" -> N[Count[fine, -1, 2]/res^2], "BoxUncertainty" -> Map[(#[[2]] - #[[1]])/(res - 1) &, range]|>]];

componentBox[comps_, k_, {{u1_, u2_}, {v1_, v2_}}, n_, per_] := With[{p = Position[comps, k]},
   {{u1 + (MinMax[p[[All, 2]]] - 1) (u2 - u1)/(n - 1), v1 + (MinMax[p[[All, 1]]] - 1) (v2 - v1)/(n - 1)}, (per[[1]] === None && MemberQ[p[[All, 2]], 1 | n]) || (per[[2]] === None && MemberQ[p[[All, 1]], 1 | n])}];
overlapQ[a_, b_, tol_] := And @@ MapThread[#1[[1]] - #3 <= #2[[2]] && #2[[1]] - #3 <= #1[[2]] &, {a, b, tol}];

(* range used by the analyses: the one given to the call, the one of the system, or the box of the region *)
projectionRange[sys_, given_ : Automatic] := Which[
  rangeQ[given], N[given],
  given =!= Automatic, fail["opt", {"ProjectionRange", given}],
  rangeQ[sys["ProjectionRange"]], N[sys["ProjectionRange"]],
  True, With[{r = admissibleRegion[sys]["Range"]}, If[rangeQ[r], r, fail["autorange"]]]];

End[];
EndPackage[];

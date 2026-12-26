(* ::Package:: *)
(* Discriminant: D = {b : some real w has H(b, w) = E and H_w(b, w) = 0}. E. Chan-Lopez, arXiv:2609.16715.
   Polynomial and piecewise polynomial fibres: the lift variable is eliminated with Discriminant. The algebraic set can
   have points whose common roots are complex, so sample points of every component are validated and classified:
     fold class   "RegularFold", "DegenerateFibre" (H_ww = 0) or "DegenerateBase" (H_u = H_v = 0)
     role         boundary of the admissible region, interior point or exterior point
   Strictly convex coercive fibres: D is the zero level of the minimum over the fibre (Proposition 4.3).
   Other fibres: changes of the number of roots on a grid. *)

BeginPackage["EChanLopez`PoincareSectionTools`Geometry`Discriminant`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`",
   "EChanLopez`PoincareSectionTools`Core`Fibre`", "EChanLopez`PoincareSectionTools`Core`OrbitData`", "EChanLopez`PoincareSectionTools`Geometry`AdmissibleRegion`"}];

{discriminant};

Begin["`Private`"];

Options[PoincareDiscriminant] = {"ProjectionRange" -> Automatic};
defineObjectMessages[PoincareDiscriminant];

PoincareDiscriminant[sys_, opts : OptionsPattern[]] := catchFor[PoincareDiscriminant, Module[{o},
   checkOptions[PoincareDiscriminant, {opts}]; o = optionValues[PoincareDiscriminant, {opts}];
   If[! systemQ[sys], fail["sys", {Short[sys]}]];
   discriminant[sys, projectionRange[sys, o["ProjectionRange"]]]]];

u = \[FormalU]; v = \[FormalV];
$cache = <||>;
discriminant[sys_, range_] := bounded[$cache, {sys["ID"], range}, 64, compute[sys, range]];

compute[sys_, range_] := Module[{F = fibreModel[sys]["Expression"], pieces, r},
  F = TimeConstrained[Simplify[F, Element[{u, v, W}, Reals]], 15, F];
  pieces = piecesOf[F];
  r = Which[
    AllTrue[pieces, polynomialInLift[#[[1]]] &], algebraic[sys, pieces, range],
    fibreModel[sys]["Class"] === "ConvexCoercive", convex[sys, range],
    True, byGrid[sys, F, range]];
  Join[<|"Type" -> "PoincareDiscriminant", "Status" -> "Computed"|>, r, summary[r], <|"Range" -> range, "System" -> sys, "Provenance" -> <|"System" -> sys["ID"], "Options" -> <|"ProjectionRange" -> range|>|>|>]];
polynomialInLift[e_] := PolynomialQ[Numerator[Together[e]], W] && FreeQ[Denominator[Together[e]], W];
algebraicQ[e_] := PolynomialQ[e, {u, v}];

piecesOf[F_] := Module[{p = PiecewiseExpand[F, Element[{u, v, W}, Reals]], before = False, out},
  If[Head[p] =!= Piecewise, Return[{{F, True}}]];
  out = Map[With[{r = {#[[1]], Simplify[#[[2]] && ! before]}}, before = before || #[[2]]; r] &, p[[1]]];
  Select[Append[out, {p[[2]], Simplify[! before]}], #[[2]] =!= False &]];

inside[{a_, b_}, r_] := r[[1, 1]] <= a <= r[[1, 2]] && r[[2, 1]] <= b <= r[[2, 2]];
gradient[P_] := With[{g = D[P, {{u, v}}]}, Function[b, N[g /. Thread[{u, v} -> b]]]];
blank = <|"DegreeDropSet" -> {}, "RemovedFactors" -> {}, "SpecialPoints" -> {}, "GridPoints" -> {}|>;

algebraic[sys_, pieces_, range_] := Module[{scale = Max[range[[All, 2]] - range[[All, 1]]], comps = {}, special = {}, drop = {}, removed = {}},
  Scan[Function[pc, Module[{q = Together[pc[[1]]], num, den, d, lc, facs},
     num = Numerator[q]; den = Denominator[q]; d = Exponent[num, W];
     If[! FreeQ[den, u | v], AppendTo[removed, <|"Factor" -> den, "Piece" -> pc[[2]]|>]];
     If[d >= 1,
       lc = Coefficient[num, W, d];
       (* where the leading coefficient vanishes the degree drops and a root goes to infinity *)
       If[! FreeQ[lc, u | v], AppendTo[drop, <|"Factor" -> lc, "Piece" -> pc[[2]]|>]]];
     If[d >= 2,
       facs = Map[<|"Factor" -> #[[1]], "Multiplicity" -> #[[2]], "Piece" -> pc[[2]]|> &, Select[FactorList[Discriminant[num, W]], ! FreeQ[#[[1]], u | v] &]];
       comps = Join[comps, Map[component[sys, num, #, range, scale] &, facs]];
       special = Join[special, intersections[sys, num, facs, range, scale]]]]], pieces];
  Join[blank, <|"Method" -> "Elimination", "Reliability" -> "NumericallyValidated", "AlgebraicSet" -> If[AllTrue[comps, algebraicQ[#["Factor"]] &], "Exact", Missing["NotAlgebraic"]], "Components" -> comps,
    "SpecialPoints" -> Join[Flatten[Lookup[comps, "SingularPoints", {}], 1], special], "DegreeDropSet" -> drop, "RemovedFactors" -> removed|>]];

contour[P_, range_] := Cases[Normal[ContourPlot[Evaluate[P == 0], Evaluate[{u, Sequence @@ range[[1]]}], Evaluate[{v, Sequence @@ range[[2]]}], PlotPoints -> 40, MaxRecursion -> 2]], Line[l_] :> l, Infinity];
sample[lines_] := Flatten[Map[If[Length[#] > 12, #[[Round[Subdivide[1, Length[#], 12]]]], #] &, lines], 1];

(* one irreducible factor: sample points on its zero set, singular points and classification *)
component[sys_, num_, fac_, range_, scale_] := Module[{P = fac["Factor"], cond = fac["Piece"], g, lines, pts, recs, sing},
  g = gradient[P];
  lines = contour[P, range];
  pts = Select[DeleteCases[Map[project[P, g, #] &, sample[lines]], $Failed], TrueQ[cond /. Thread[{u, v} -> #]] &];
  sing = singular[sys, num, P, cond, range, scale];
  recs = Map[Function[p, With[{r = classify[sys, num, p, scale, g[p]]},
      (* the normal is not defined at a singular point, so the role is not decided near it *)
      If[AnyTrue[Lookup[sing, "Point", {}], Norm[# - p] < 0.02 scale &], Append[r, "Role" -> "NearSingularPoint"], r]]], pts];
  <|"Factor" -> P, "Multiplicity" -> fac["Multiplicity"], "Piece" -> cond, "Kind" -> Which[pts =!= {}, "Curve", sing =!= {}, "IsolatedPoints", True, "EmptyInRange"],
    "Samples" -> recs, "RealRoots" -> Counts[Lookup[recs, "RealRoot", {}]], "FoldClasses" -> Counts[Lookup[recs, "FoldClass", {}]], "Roles" -> Counts[Lookup[recs, "Role", {}]], "SingularPoints" -> sing|>];

(* a point of a contour is moved along the gradient to the zero set *)
project[P_, g_, p_] := Module[{n = g[p], s, r},
  If[Norm[n] == 0, Return[p]];
  n = n/Norm[n];
  (* points where FindRoot does not converge are discarded *)
  r = Quiet[Check[s /. FindRoot[P /. Thread[{u, v} -> p + s n], {s, 0.}], $Failed]];
  If[r === $Failed, r, p + r n]];

classify[sys_, num_, b_, scale_, normal_] := Module[{f = N[num /. Thread[{u, v} -> b]], dom = liftDomain[sys], crit, tol, common},
  crit = Select[W /. NSolve[D[f, W] == 0, W, Reals], realQ[#] && dom[[1]] <= # <= dom[[2]] &];
  tol = 10^-7 (1 + Max[Abs[CoefficientList[f, W]]]);
  common = Select[crit, Abs[f /. W -> #] <= tol &];
  <|"Point" -> b, "CommonRoots" -> common, "RealRoot" -> If[common === {}, "ComplexOnly", "Validated"],
    "FoldClass" -> If[common === {}, Missing["NoRealCommonRoot"], foldClass[num, b, First[MinimalBy[common, Abs[f /. W -> #] &]]]],
    "Role" -> If[normal === None, roleOfPoint[sys, b, scale], roleOfCurve[sys, b, normal, scale]]|>];

foldClass[num_, b_, w0_] := Module[{at = Append[Thread[{u, v} -> b], W -> w0], sc},
  sc = 1 + Norm[N[D[num, {{u, v, W}, 2}] /. at], Infinity];
  Which[Abs[N[D[num, {W, 2}] /. at]] <= 10^-8 sc, "DegenerateFibre", Norm[N[D[num, {{u, v}}] /. at]] <= 10^-8 sc, "DegenerateBase", True, "RegularFold"]];

roleOfCurve[sys_, b_, g_, scale_] := Module[{n = If[Norm[g] > 0, g/Norm[g], {1., 0.}], a},
  a = {admissibility[sys, b + 10^-4 scale n], admissibility[sys, b - 10^-4 scale n]};
  Which[MemberQ[a, -1], "Undetermined", a[[1]] != a[[2]], "AdmissibilityBoundary", a[[1]] == 1, "InteriorDiscriminant", True, "ExteriorDiscriminant"]];
roleOfPoint[sys_, b_, scale_] := Module[{a = Table[admissibility[sys, b + 10^-4 scale {Cos[t], Sin[t]}], {t, 0., 7 Pi/4, Pi/4}]},
  Which[MemberQ[a, -1], "Undetermined", Min[a] == 1, "InteriorIsolatedPoint", Max[a] == 0, If[admissibility[sys, b] == 1, "IsolatedAdmissiblePoint", "ExteriorDiscriminant"], True, "BoundarySingularPoint"]];

(* real solutions of a polynomial system in the range; if Solve cannot give them the list says so *)
solutions[eqs_, range_] := Module[{s = TimeConstrained[Quiet[Solve[eqs, {u, v}, Reals]], 20, $Failed]},
  If[! ListQ[s], Return[{}]];
  Select[N[{u, v} /. s], VectorQ[#, realQ] && inside[#, range] &]];

(* singular points are found exactly, so only for algebraic factors *)
singular[sys_, num_, P_, cond_, range_, scale_] := If[! algebraicQ[P], {}, Map[Function[p, With[{h = Det[N[D[P, {{u, v}, 2}] /. Thread[{u, v} -> p]]]},
     Join[classify[sys, num, p, scale, None], <|"SingularKind" -> Which[h > 10^-10, "IsolatedPoint", h < -10^-10, "Node", True, "CuspOrDegenerate"], "Factor" -> P|>]]],
   solutions[P == 0 && D[P, u] == 0 && D[P, v] == 0 && cond, range]]];
intersections[sys_, num_, facs_, range_, scale_] := Flatten[Map[Function[pair,
     Map[Join[classify[sys, num, #, scale, None], <|"SingularKind" -> "Intersection", "Factor" -> pair[[All, "Factor"]]|>] &,
       solutions[pair[[1, "Factor"]] == 0 && pair[[2, "Factor"]] == 0 && pair[[1, "Piece"]], range]]], Subsets[Select[facs, algebraicQ[#["Factor"]] &], {2}]], 1];

(* zero level of the minimum over the fibre, by interpolation on a grid and correction along the gradient *)
convex[sys_, range_] := Module[{n = 161, scale = Max[range[[All, 2]] - range[[All, 1]]], us, vs, z, ip, lines, pts, m, grad, h},
  us = Subdivide[##, n - 1] & @@ N[range[[1]]]; vs = Subdivide[##, n - 1] & @@ N[range[[2]]];
  z = convexMinimum[sys, ConstantArray[us, n], Transpose[ConstantArray[vs, n]]][[2]];
  ip = ListInterpolation[Transpose[z], N[range]];
  lines = contour[ip[u, v], range];
  h = 10^-5 scale;
  m[p_] := convexMinimum[sys, p[[1]], p[[2]]][[2]];
  grad[p_] := {m[p + {h, 0}] - m[p - {h, 0}], m[p + {0, h}] - m[p - {0, h}]}/(2 h);
  pts = Map[Function[p0, Module[{p = p0, g}, Do[g = grad[p]; If[g . g > 0, p = p - m[p] g/g . g], {4}]; p]], sample[lines]];
  Join[blank, <|"Method" -> "ConvexMinimum", "Reliability" -> "NumericallyValidated", "AlgebraicSet" -> Missing["NotAlgebraic"], "Components" -> If[pts === {}, {}, With[{recs = Map[Function[p, With[{g = grad[p]},
          <|"Point" -> p, "CommonRoots" -> {convexMinimum[sys, p[[1]], p[[2]]][[1]]}, "RealRoot" -> If[Abs[m[p]] <= 10^-7 (1 + Abs[N[sys["Energy"]]]), "Validated", "ComplexOnly"],
            "FoldClass" -> If[Norm[g] <= 10^-8, "DegenerateBase", "RegularFold"], "Role" -> roleOfCurve[sys, p, g, scale]|>]], pts]},
        {<|"Factor" -> Missing["NotAlgebraic"], "Multiplicity" -> 1, "Piece" -> True, "Kind" -> "Curve", "Lines" -> lines, "Samples" -> recs, "RealRoots" -> Counts[Lookup[recs, "RealRoot"]],
          "FoldClasses" -> Counts[Lookup[recs, "FoldClass"]], "Roles" -> Counts[Lookup[recs, "Role"]], "SingularPoints" -> {}|>}]]|>]];

(* double roots inside a region with a constant number of roots are not detected *)
byGrid[sys_, F_, range_] := Module[{n = 50, dom = liftDomain[sys], s, count, us, vs, grid, pts},
  us = Subdivide[##, n - 1] & @@ N[range[[1]]]; vs = Subdivide[##, n - 1] & @@ N[range[[2]]];
  s = Subdivide[N[Max[dom[[1]], -10]], N[Min[dom[[2]], 10]], 300];
  count[a_, b_] := With[{y = Quiet[N[F /. {u -> a, v -> b, W -> #}]] & /@ s}, If[VectorQ[y, realQ], Count[Differences[Sign[y]], _?(# != 0 &)], -1]];
  grid = Table[count[a, b], {b, vs}, {a, us}];
  pts = Flatten[Table[If[(j < n && grid[[i, j]] != grid[[i, j + 1]]) || (i < n && grid[[i, j]] != grid[[i + 1, j]]), {us[[j]], vs[[i]]}, Nothing], {i, n}, {j, n}], 1];
  Join[blank, <|"Method" -> "RootCountGrid", "Reliability" -> "Estimated", "AlgebraicSet" -> Missing["NotAlgebraic"], "Components" -> {}, "GridPoints" -> pts|>]];

(* D is the boundary of the region exactly when no validated point is interior (Theorem 5.1) *)
summary[r_] := Module[{pts = Join[Flatten[Lookup[r["Components"], "Samples", {}], 1], r["SpecialPoints"]], ok, roles},
  ok = Select[pts, #["RealRoot"] === "Validated" &]; roles = Lookup[ok, "Role", {}];
  <|"ValidatedPoints" -> Length[ok], "UnvalidatedPoints" -> Length[pts] - Length[ok], "InteriorPoints" -> Lookup[Select[ok, MatchQ[#["Role"], "InteriorDiscriminant" | "InteriorIsolatedPoint"] &], "Point", {}],
    "BoundaryEqualsDiscriminant" -> If[r["Method"] === "RootCountGrid" || MemberQ[roles, "Undetermined"], Missing["Undetermined"],
      SubsetQ[{"AdmissibilityBoundary", "BoundarySingularPoint", "IsolatedAdmissiblePoint", "NearSingularPoint"}, Union[roles]]]|>];

End[];
EndPackage[];

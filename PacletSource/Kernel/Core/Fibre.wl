(* ::Package:: *)
(* Fibre: the function f(w) = H(b, w) - E of the lift variable w over a base point b = {u, v}, and its real roots.
   There is one solver with four methods, and each result says how far it can be trusted:
     polynomial and piecewise polynomial fibres    exact real algebra                          "Exact"
     bounded lift domain                           interval enclosures                         "IntervalEnclosure"
     strictly convex and coercive fibres           convexity, signs verified by enclosures     "IntervalEnclosure"
     any other fibre                               numerical search                            "Estimated"
   Interval methods: Moore, Kearfott and Cloud, Introduction to Interval Analysis, SIAM (2009). *)

BeginPackage["EChanLopez`PoincareSectionTools`Core`Fibre`",
  {"EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`"}];

{fibre, fibreModel, fibreRoots, fibreState, enclosure, enclosedRoots, convexRoots, estimatedRoots, refineRoot, liftDomain, W};

Begin["`Private`"];

(* state over {u, v} with lift value w; the section variable has its section value *)
fibreState[sys_, {u_, v_}, w_] := sys["Lift"] /. {\[FormalU] -> u, \[FormalV] -> v, \[FormalW] -> w};

liftDomain[sys_] := Replace[recOption[sys, "LiftDomain"], Automatic | All -> {-Infinity, Infinity}];
boundedQ[{a_, b_}] := a =!= -Infinity && b =!= Infinity;
domainCondition[{a_, b_}] := And @@ {If[a === -Infinity, True, W > Rationalize[a, 0]], If[b === Infinity, True, W < Rationalize[b, 0]]};

(* approximate numbers become exact, so every statement refers to one definite problem *)
fibre[sys_, {u_, v_}] := Module[{f, pieces, type, exact = True},
  f = Rationalize[(sys["Hamiltonian"] /. Thread[zs -> fibreState[sys, Rationalize[{u, v}, 0], W]]) - sys["Energy"], 0];
  (* coefficients such as Cos[1/3] are replaced by rational numbers with 50 digits, and the result is not called exact *)
  If[PolynomialQ[f, W] && ! FreeQ[f, $transcendental], exact = False; f = FromDigits[Reverse[Rationalize[N[CoefficientList[f, W], 60], 10^-50]], W]];
  type = Which[PolynomialQ[f, W], "Polynomial",
    Head[pieces = PiecewiseExpand[f]] === Piecewise && piecewisePolynomialQ[pieces], "PiecewisePolynomial",
    True, "General"];
  <|"Expression" -> f, "Type" -> type, "Exact" -> exact, "BasePoint" -> {u, v}, "Domain" -> liftDomain[sys],
    "Pieces" -> If[type === "PiecewisePolynomial", disjointPieces[pieces], Missing["NotApplicable"]]|>];

$transcendental = Pi | E | Degree | GoldenRatio | EulerGamma | Catalan | _Sin | _Cos | _Tan | _Cot | _Sec | _Csc | _Sinh | _Cosh | _Tanh | _Log | _ArcSin | _ArcCos | _ArcTan | _ArcSinh | _ArcCosh | _ArcTanh;
piecewisePolynomialQ[p_] := AllTrue[Append[p[[1, All, 1]], p[[2]]], PolynomialQ[#, W] &] &&
   AllTrue[p[[1, All, 2]], Complement[Variables[# /. {Less | LessEqual | Greater | GreaterEqual | Equal | Unequal | Inequality -> List, And | Or | Not -> List}],
        {W, List, Less, LessEqual, Greater, GreaterEqual}] === {} &];
(* the first condition that holds is the one that applies *)
disjointPieces[p_] := Module[{before = False, out},
  out = Map[Function[c, With[{r = Reduce[c[[2]] && ! before, W, Reals]}, before = before || c[[2]]; {c[[1]], r}]], p[[1]]];
  Select[Append[out, {p[[2]], Reduce[! before, W, Reals]}], #[[2]] =!= False &]];

result[roots_, reliability_, method_, reason_ : None] :=
  <|"Roots" -> SortBy[roots, N[#["Value"], 30] &], "Reliability" -> reliability, "Method" -> method, "Reason" -> reason|>;
root[w_, mult_, iv_] := <|"Value" -> w, "Multiplicity" -> mult, "IsolatingInterval" -> iv|>;

fibreRoots[sys_, fib_] := Switch[fib["Type"],
  "Polynomial", With[{r = polynomialRoots[fib["Expression"], domainCondition[fib["Domain"]]]}, If[fib["Exact"] || r["Reliability"] =!= "Exact", r, Append[r, "Reliability" -> "NumericallyValidated"]]],
  "PiecewisePolynomial", piecewiseRoots[fib["Pieces"], domainCondition[fib["Domain"]]],
  _, Which[
    boundedQ[fib["Domain"]], enclosedRoots[fib["Expression"], fib["Domain"], recOption[sys, "IntervalDepth"]],
    fibreModel[sys]["Class"] === "ConvexCoercive", convexRoots[fib["Expression"]],
    True, estimatedRoots[fib["Expression"], fib["Domain"]]]];

(* ---- polynomials: the factors of the square-free decomposition have no common roots ---- *)
polynomialRoots[p_, dom_] := Module[{factors, sols},
  If[PossibleZeroQ[p], Return[result[{}, "Undetermined", None, "The energy relation holds on the whole fibre"]]];
  factors = Select[FactorSquareFreeList[p], ! FreeQ[#[[1]], W] &];
  sols = Map[{Solve[#[[1]] == 0 && dom, W, Reals], #[[2]]} &, factors];
  If[! AllTrue[sols[[All, 1]], MatchQ[#, {{_ -> _?NumericQ} ...}] &], Return[result[{}, "Undetermined", None, "The equation could not be solved"]]];
  result[Flatten[Map[Function[s, Map[root[#[[1, 2]], s[[2]], isolating[#[[1, 2]]]] &, s[[1]]]], sols], 1], "Exact", "RealAlgebra"]];
isolating[r_Root] := Quiet[Check[IsolatingInterval[r], Missing["NotAvailable"]]];
isolating[r_] := {r, r};

piecewiseRoots[pieces_, dom_] := Module[{parts = Map[polynomialRoots[#[[1]], dom && #[[2]]] &, pieces]},
  If[AnyTrue[parts, #["Reliability"] =!= "Exact" &], Return[result[{}, "Undetermined", None, "The energy relation holds on part of the fibre"]]];
  result[DeleteDuplicatesBy[Flatten[Lookup[parts, "Roots"], 1], #["Value"] &], "Exact", "RealAlgebra"]];

(* ---- interval enclosures ----
   enclosure[e, box] gives an Interval that contains the values of e on the box, or $Failed. It is $Failed whenever e
   has a function outside the list below, or the box is not inside the real domain of every operation: an expression
   that is not real on part of the box says nothing about its roots there. *)
enclosure[e_, box_] := Catch[enc[prepare[e], box], $noEnclosure, $Failed &];
prepare[e_] := e /. {Abs -> RealAbs, Tan[x_] :> Sin[x]/Cos[x], Cot[x_] :> Cos[x]/Sin[x], Sec[x_] :> 1/Cos[x], Csc[x_] :> 1/Sin[x],
    Coth[x_] :> Cosh[x]/Sinh[x], Sech[x_] :> 1/Cosh[x], Csch[x_] :> 1/Sinh[x]};
no[] := Throw[$Failed, $noEnclosure];
check[r : Interval[{a_, b_}]] := If[TrueQ[Element[a, Reals] && Element[b, Reals] && Abs[a] < 10^300 && Abs[b] < 10^300], r, no[]];
check[_] := no[];
lo[Interval[{a_, _}]] := a;
hi[Interval[{_, b_}]] := b;
(* results that cannot be negative keep an exact zero as their lower end *)
positive[Interval[{a_, b_}]] := If[a <= 0, Interval[{0, b}], Interval[{a, b}]];
(* one more unit of rounding in each direction for the elementary functions *)
wide[Interval[{a_, b_}]] := check[Interval[{a - 2.^-50 Abs[a] - 10.^-300, b + 2.^-50 Abs[b] + 10.^-300}]];
wide[_] := no[];

enc[W, box_] := box;
enc[n_Integer, _] /; Abs[n] < 2^53 := Interval[{n, n}];
enc[c_?NumericQ, _] := With[{n = N[c]}, If[TrueQ[Im[n] == 0], wide[Interval[{n, n}]], no[]]];
enc[e_Plus, box_] := check[Plus @@ Map[enc[#, box] &, List @@ e]];
enc[e_Times, box_] := check[Times @@ Map[enc[#, box] &, List @@ e]];
enc[Power[E, x_], box_] := wide[Exp[enc[x, box]]];
enc[Power[x_, n_Integer], box_] := With[{i = enc[x, box]}, If[n < 0 && lo[i] <= 0 <= hi[i], no[], If[EvenQ[n], positive, Identity][wide[i^n]]]];
enc[Power[x_, r_?NumericQ], box_] := With[{i = enc[x, box]}, If[lo[i] < 0 || (r < 0 && lo[i] <= 0), no[], positive[wide[i^r]]]];
enc[Power[x_, y_], box_] := enc[Exp[y Log[x]], box];
enc[Log[x_], box_] := With[{i = enc[x, box]}, If[lo[i] <= 0, no[], wide[Log[i]]]];
enc[(f : ArcSin | ArcCos)[x_], box_] := With[{i = enc[x, box]}, If[lo[i] < -1 || hi[i] > 1, no[], wide[f[i]]]];
enc[ArcCosh[x_], box_] := With[{i = enc[x, box]}, If[lo[i] < 1, no[], wide[ArcCosh[i]]]];
enc[ArcTanh[x_], box_] := With[{i = enc[x, box]}, If[lo[i] <= -1 || hi[i] >= 1, no[], wide[ArcTanh[i]]]];
enc[(f : Sin | Cos | Sinh | Cosh | Tanh | ArcTan | ArcSinh)[x_], box_] := wide[f[enc[x, box]]];
enc[RealAbs[x_], box_] := With[{i = enc[x, box]}, Which[lo[i] >= 0, i, hi[i] <= 0, -i, True, Interval[{0, Max[-lo[i], hi[i]]}]]];
enc[_, _] := no[];

signOf[$Failed] := 0;
signOf[i_] := Which[lo[i] > 0, 1, hi[i] < 0, -1, True, 0];
signAt[f_, x_] := signOf[enclosure[f, boxOf[x, x]]];

(* Branch and bound on a bounded domain. A box is discarded only if a valid enclosure excludes zero; a root is
   accepted only if the derivative excludes zero and the signs at the two ends are verified. If any box remains
   undecided, the answer is "Undetermined": in particular, no absence of roots is claimed. *)
$split = 499/1024; (* not the midpoint, so that simple rational roots do not fall on the ends of the boxes *)
$maxBoxes = 6000;
(* Interval moves approximate ends outward, also 0., so an end at zero is written as an exact zero: a box that starts at
   zero has no negative points *)
boxOf[a_, b_] := Interval[{If[a == 0, 0, a], If[b == 0, 0, b]}];
enclosedRoots[f_, {a0_, b0_}, maxDepth_] := Module[
  {g = prepare[f], dg, stack, a, b, depth, box, F, D1, mid, found = {}, open = 0, n = 0, invalid = False},
  dg = D[g, W];
  stack = {{N[a0], N[b0], 0}};
  While[stack =!= {} && n < $maxBoxes,
    n++; {a, b, depth} = First[stack]; stack = Rest[stack];
    box = boxOf[a, b];
    F = enclosure[g, box];
    If[F =!= $Failed && signOf[F] != 0, Continue[]];
    D1 = If[F === $Failed, $Failed, enclosure[dg, box]];
    mid = a + (b - a) $split;
    (* mean value form, which is sharper on small boxes *)
    If[D1 =!= $Failed,
      With[{c = enclosure[g, boxOf[mid, mid]]},
        If[c =!= $Failed && signOf[c + D1 (box - boxOf[mid, mid])] != 0, Continue[]]]];
    Which[
      D1 =!= $Failed && signOf[D1] != 0 && signAt[g, a] signAt[g, b] == -1,
        AppendTo[found, root[bisect[g, a, b], 1, {a, b}]],
      depth >= maxDepth || mid <= a || mid >= b, open++; If[F === $Failed, invalid = True],
      True, stack = Join[{{a, mid, depth + 1}, {mid, b, depth + 1}}, stack]]];
  If[open == 0 && stack === {},
    result[found, "IntervalEnclosure", "IntervalBisection"],
    result[found, "Undetermined", "IntervalBisection",
      If[invalid, "The energy relation has no valid enclosure on part of the lift domain", "Some boxes could not be decided"]]]];

(* neighbouring machine numbers; an inequality between them would be decided with a tolerance *)
closeQ[l_, r_] := Abs[r - l] <= 2.^-52 Max[Abs[l], Abs[r]];

(* numerical position of a root between two points with opposite signs *)
bisect[f_, a_, b_] := Module[{F = Function[x, N[f /. W -> x]], l = N[a], r = N[b], m, s},
  s = Sign[F[l]];
  Do[m = (l + r)/2; If[closeQ[l, r], Break[]]; If[Sign[F[m]] == s, l = m, r = m], {200}];
  (l + r)/2];

(* a root with more digits, for integrations with a higher working precision *)
refineRoot[fib_, w_, prec_] := Which[
  prec === MachinePrecision, N[w],
  ExactNumberQ[w] || (NumericQ[w] && Precision[w] === Infinity), N[w, prec],
  True, With[{r = Quiet[Check[W /. FindRoot[fib["Expression"], {W, SetPrecision[w, prec]}, WorkingPrecision -> prec], $Failed]]},
    If[NumberQ[r] && Abs[r - w] < 10^-6 (1 + Abs[w]), r, SetPrecision[w, prec]]]];

(* ---- strictly convex, coercive fibres ----
   Such a fibre has 2, 1 or 0 roots according to the sign of its minimum. The sign is verified:
     two roots   a point where f < 0;
     no root     two points a < b with f'(a) < 0 < f'(b) and f(a), f(b) > 0 whose tangents are positive where they
                 cross, because a convex function lies above its tangents.
   If neither can be verified, the base point is too close to the fold for machine numbers and the result is only
   "NumericallyValidated". *)
convexRoots[f_] := Module[{df = D[f, W], wm, fm, sides, ok},
  wm = convexMinimizer[df]; fm = N[f /. W -> SetPrecision[wm, 40]];
  Which[
    signAt[f, wm] == -1,
      sides = {bracket[f, wm, -1], bracket[f, wm, 1]};
      ok = FreeQ[sides, $Failed];
      If[ok, result[Map[root[bisect[f, #[[1]], #[[2]]], 1, #] &, sides], "IntervalEnclosure", "Convexity"],
        result[{}, "Undetermined", "Convexity", "The roots could not be bracketed"]],
    noRootQ[f, df, wm], result[{}, "IntervalEnclosure", "Convexity"],
    True, nearFold[f, df, wm, fm]]];

convexMinimizer[df_] := Module[{F = Function[x, N[df /. W -> x]], l = -1., r = 1., m},
  Do[If[F[l] < 0, Break[], l = 2 l], {200}];
  Do[If[F[r] > 0, Break[], r = 2 r], {200}];
  Do[m = (l + r)/2; If[closeQ[l, r], Break[]]; If[F[m] > 0, r = m, l = m], {200}];
  (l + r)/2];

bracket[f_, wm_, dir_] := Module[{L = 1., out = $Failed},
  Do[If[signAt[f, wm + dir L] == 1, out = Sort[{wm, wm + dir L}]; Break[]]; L = 2 L, {200}];
  out];

noRootQ[f_, df_, wm_] := AnyTrue[Range[-4, 26], tangentTest[f, df, wm - 2.^-#, wm + 2.^-#] &];
tangentTest[f_, df_, a_, b_] := Module[{fa, fb, da, db, x, A, B, sa, sb, ax, bx},
  If[! a < b, Return[False]];
  {fa, fb} = Map[enclosure[f, boxOf[#, #]] &, {a, b}];
  {da, db} = Map[enclosure[df, boxOf[#, #]] &, {a, b}];
  If[MemberQ[{fa, fb, da, db}, $Failed], Return[False]];
  If[! (signOf[fa] == 1 && signOf[fb] == 1 && signOf[da] == -1 && signOf[db] == 1), Return[False]];
  (* lower bounds of the tangents on [a, b], intersected in exact arithmetic *)
  {A, B, sa, sb, ax, bx} = SetPrecision[{lo[fa], lo[fb], lo[da], hi[db], a, b}, Infinity];
  x = (B - A + sa ax - sb bx)/(sa - sb);
  A + sa (x - ax) > 0];

nearFold[f_, df_, wm_, fm_] := Module[{w = refineRoot[<|"Expression" -> df|>, wm, 40], c, d},
  c = N[f /. W -> w, 30]; d = N[D[df, W] /. W -> w, 30];
  Which[
    Abs[c] <= 10^-15 (1 + Abs[w]), result[{root[N[w], 2, {N[w], N[w]}]}, "NumericallyValidated", "Convexity"],
    c > 0, result[{}, "NumericallyValidated", "Convexity"],
    True, With[{h = 4 Sqrt[-2 c/d]}, result[Map[root[N[W /. FindRoot[f, {W, w + # h/4, w + # h/2}, WorkingPrecision -> 40]], 1, Sort[N[{w, w + # h}]]] &, {-1, 1}],
      "NumericallyValidated", "Convexity"]]]];

(* ---- any other fibre: every root is checked, but roots can be missing ---- *)
estimatedRoots[f_, {a_, b_}] := Module[{F = Function[x, N[f /. W -> x]], seeds, r},
  seeds = Union[Subdivide[-10., 10., 40], Subdivide[-100., 100., 80]];
  (* FindRoot reports every seed that does not converge; those seeds are simply not used *)
  r = Quiet[Map[Check[W /. FindRoot[f, Evaluate[{W, #}]], Nothing] &, seeds]];
  r = Select[r, realQ[#] && a < # < b && realQ[F[#]] && Abs[F[#]] < 10^-9 &];
  r = Map[First, Split[Sort[r], Abs[#1 - #2] < 10^-7 (1 + Abs[#1]) &]];
  result[Map[root[#, Missing["Unknown"], Missing["NotAvailable"]] &, r], "Estimated", "NumericalSearch"]];

(* ---- the fibre over a symbolic base point ---- *)
$models = <||>;
fibreModel[sys_] := bounded[$models, sys["ID"], 64, computeModel[sys]];
computeModel[sys_] := Module[{f, u = \[FormalU], v = \[FormalV], poly, deg, lead, whole = ! boundedQ[liftDomain[sys]] && liftDomain[sys] === {-Infinity, Infinity}, convex = False},
  f = Rationalize[(sys["Hamiltonian"] /. Thread[zs -> fibreState[sys, {u, v}, W]]) - sys["Energy"], 0];
  poly = PolynomialQ[f, W];
  If[poly, deg = Exponent[f, W]; lead = Coefficient[f, W, deg];
    lead = Which[NumericQ[lead], Sign[lead], deg == 2 && TrueQ[Quiet[TimeConstrained[Simplify[lead > 0, Element[{u, v}, Reals]], 5, False]]], 1, True, Missing["Variable"]],
    deg = lead = Missing["NotPolynomial"];
    If[whole, convex = convexQ[f, u, v] && limitQ[f, u, v, Infinity] && limitQ[f, u, v, -Infinity]]];
  <|"Expression" -> f, "BaseVariables" -> {u, v}, "Degree" -> deg, "LeadingSign" -> lead, "DomainRestricted" -> ! whole,
    "Class" -> Which[! poly && convex, "ConvexCoercive", ! poly, "General", ! whole, "PolynomialOnDomain", MissingQ[lead], "PolynomialVariableLeading",
      OddQ[deg], "OddDegree", lead > 0 && deg == 2, "CoerciveQuadratic", lead > 0, "Coercive", True, "AntiCoercive"]|>];
(* both properties are proved symbolically or not used *)
convexQ[f_, u_, v_] := TrueQ[Quiet[TimeConstrained[Simplify[D[f, {W, 2}] > 0, Element[{u, v, W}, Reals]], 15, False]]];
limitQ[f_, u_, v_, s_] := TrueQ[Quiet[TimeConstrained[Limit[f, W -> s, Assumptions -> Element[{u, v}, Reals]], 15, False]] === Infinity];

End[];
EndPackage[];

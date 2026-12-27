(* Systems used by the tests. They are defined here once; no test depends on another one. *)
BeginPackage["EChanLopez`PoincareSectionToolsTests`", {"EChanLopez`PoincareSectionTools`"}];
{hh, swing, osc, toda, relativistic, interior, orbit1, doubleSquare, squareLevel, flail, pendulumOscillator, curved};
{x, y, z, px, py, pz, q1, q2, p1, p2, t, a1, a2, r, th, pr, pth, ph, q, pq};
Begin["`Private`"];
hh[e_, proj_ : {y[t], py[t]}, opts___] := PoincareSystem[
   {x'[t] == px[t], px'[t] == -x[t] - 2 x[t] y[t], y'[t] == py[t], py'[t] == -y[t] - x[t]^2 + y[t]^2},
   (px[t]^2 + py[t]^2 + x[t]^2 + y[t]^2)/2 + x[t]^2 y[t] - y[t]^3/3, e, t, x[t], proj, opts];
swing[e_, opts___] := With[{r = Sqrt[x[t]^2 + (z[t] - 1)^2]}, PoincareSystem[
   {x'[t] == px[t], px'[t] == x[t] (-4 + 3/r), z'[t] == pz[t], pz'[t] == 3 - 3/r + (-4 + 3/r) z[t]},
   (px[t]^2 + pz[t]^2)/2 + z[t] + 2 (3/4 - r)^2 - 1/8, e, t, x[t], {z[t], pz[t]}, opts]];
osc[w_, e_ : 1, opts___] := PoincareSystem[{x'[t] == px[t], px'[t] == -x[t], y'[t] == py[t], py'[t] == -w^2 y[t]},
   (x[t]^2 + px[t]^2 + py[t]^2 + w^2 y[t]^2)/2, e, t, x[t], {y[t], py[t]}, opts];
toda[opts___] := With[{a = Exp[2 y[t] + 2 Sqrt[3] x[t]], b = Exp[2 y[t] - 2 Sqrt[3] x[t]], c = Exp[-4 y[t]]}, PoincareSystem[
   {x'[t] == px[t], px'[t] == -Sqrt[3]/12 (a - b), y'[t] == py[t], py'[t] == -(a + b - 2 c)/12},
   (px[t]^2 + py[t]^2)/2 + (a + b + c)/24 - 1/8, 1, t, x[t], {px[t], py[t]}, opts]];
relativistic[e_, opts___] := With[{g = Sqrt[1 + p1[t]^2 + p2[t]^2]}, PoincareSystem[
   {q1'[t] == p1[t]/g, p1'[t] == -q1[t] (1 + q2[t]), q2'[t] == p2[t]/g, p2'[t] == (-q1[t]^2 - q2[t] (2 + q2[t]))/2},
   g + (q1[t]^2 + q2[t]^2)/2 + q1[t]^2 q2[t]/2 + q2[t]^3/6, e, t, q1[t], {q2[t], p2[t]}, opts]];
(* nondegenerate coercive fibres whose discriminant has an interior point at energy 1 *)
interior[e_, opts___] := PoincareSystem[
   {x'[t] == px[t], px'[t] == 0, y'[t] == 4 (y[t]^2 + py[t]^2 - 1) py[t], py'[t] == -4 (y[t]^2 + py[t]^2 - 1) y[t]},
   px[t]^2/2 + (y[t]^2 + py[t]^2 - 1)^2, e, t, x[t], {y[t], py[t]}, opts];
(* double square pendulum: Rafat, Wheatland and Bedding, Am. J. Phys. 77 (2009) 216; unit sides and masses, g = 1 *)
squarePotential[a_, b_] := -(2 Cos[a] + Cos[b] + Sin[a])/Sqrt[2];
squareLevel[e_] := N[squarePotential[ArcTan[1/2], 0] + e/12];
squareField := squareField = Module[{c = (Cos[a1[t] - a2[t]] + Sin[a1[t] - a2[t]])/2, h},
   h = (2/3 p1[t]^2 - 2 c p1[t] p2[t] + 5/3 p2[t]^2)/(2 (10/9 - c^2)) + squarePotential[a1[t], a2[t]];
   {{a1'[t] == D[h, p1[t]], a2'[t] == D[h, p2[t]], p1'[t] == -D[h, a1[t]], p2'[t] == -D[h, a2[t]]}, h}];
doubleSquare[e_, plane_ : {a1[t]/Degree, a1'[t]/Degree}, opts___] := PoincareSystem[squareField[[1]], squareField[[2]], squareLevel[e], t, a2[t], plane, opts, "SectionCondition" -> p2[t] > 0];
(* flail triple pendulum: Przybylska and Szuminski, Chaos Solitons Fractals 53 (2013) 60; m = {1, 3, 2}, l = {1, 2, 3}, and the
   conserved momentum of the cyclic angle equal to 1 *)
flailField := flailField = Module[{d1, d2, d3, w, l, h},
   w = {d3, d1 + d3, d1 + d2 + d3};
   l = (6 w[[1]]^2 + 12 w[[2]]^2 + 18 w[[3]]^2)/2 + 6 Cos[a1[t]] w[[1]] w[[2]] + 6 Cos[a1[t] + a2[t]] w[[1]] w[[3]];
   h = Simplify[{p1[t], p2[t], 1} . Inverse[D[l, {{d1, d2, d3}, 2}]] . {p1[t], p2[t], 1}/2];
   {{a1'[t] == D[h, p1[t]], a2'[t] == D[h, p2[t]], p1'[t] == -D[h, a1[t]], p2'[t] == -D[h, a2[t]]}, h}];
flail[e_, opts___] := PoincareSystem[flailField[[1]], flailField[[2]], e, t, Sin[a1[t]], {a2[t], p2[t]}, opts, "SectionCondition" -> Cos[a1[t]] > 0 && a1'[t] > 0, "ProjectionPeriods" -> {2 Pi, None}];
pendulumOscillator[e_, opts___] := With[{h = p1[t]^2/2 - Cos[ph[t]] + (pq[t]^2 + q[t]^2)/2 - 2/5 q[t] Cos[ph[t]]}, PoincareSystem[
   {ph'[t] == D[h, p1[t]], q'[t] == D[h, pq[t]], p1'[t] == -D[h, ph[t]], pq'[t] == -D[h, q[t]]}, h, e, t, q[t], {ph[t], p1[t]}, opts, "SectionCondition" -> pq[t] > 0, "ProjectionPeriods" -> {2 Pi, None}]];
(* a particle on a surface of variable curvature: Szuminski and Elmandouh, EPL 150 (2025) 12002; m = -1, n = -3 *)
curved[e_, opts___] := With[{h = (r[t]^-3 Cos[th[t]/3] + Cos[th[t]/4]) (pr[t]^2 + pth[t]^2/r[t]^2)/2 - Cos[th[t]]/r[t]}, PoincareSystem[
   {r'[t] == D[h, pr[t]], th'[t] == D[h, pth[t]], pr'[t] == -D[h, r[t]], pth'[t] == -D[h, th[t]]}, h, e, t, r[t] == 1, {th[t], pth[t]}, opts, "SectionCondition" -> pr[t] > 0]];
orbit1 := orbit1 = PoincareOrbit[hh[0.1073], {0.2, 0.13}, 20];
End[];
EndPackage[];

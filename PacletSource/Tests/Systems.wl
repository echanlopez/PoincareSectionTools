(* Systems used by the tests. They are defined here once; no test depends on another one. *)
BeginPackage["PoincareSectionToolsTests`", {"EChanLopez`PoincareSectionTools`"}];
{hh, swing, osc, toda, relativistic, interior, orbit1};
{x, y, z, px, py, pz, q1, q2, p1, p2, t};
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
orbit1 := orbit1 = PoincareOrbit[hh[0.1073], {0.2, 0.13}, 20];
End[];
EndPackage[];

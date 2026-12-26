(* Plots and report *)
Get[FileNameJoin[{DirectoryName[$TestFileName], "Systems.wl"}]];
count := EChanLopez`PoincareSectionTools`Core`Integration`$integrationCount;
$o = PoincareOrbits[hh[1/8], {{0.1, 0.}, {0.2, 0.1}}, 60];
$po = PoincarePeriodicOrbits[hh[1/8], {{0.3, 0.}, 1}]; $ci = PoincareChaosIndicators[$o[[1]], "IndicatorTime" -> 50];
points[g_] := Cases[g, Point[p_?MatrixQ, ___] :> Length[p], Infinity];
VerificationTest[{Head[PoincareSectionPlot[$o]], points[PoincareSectionPlot[$o]] === Map[Length[#["Section"]] &, $o]}, {Graphics, True}, TestID -> "SectionPlot-OnePointPrimitiveForEachOrbit"];
VerificationTest[Head[PoincareSectionPlot[$o, $po, ImageSize -> 200]], Graphics, TestID -> "SectionPlot-WithPeriodicOrbits"];
VerificationTest[Lookup[Options[PoincareSectionPlot[$o, "ProjectionRange" -> {{-1, 1}, {-2, 2}}, ImageSize -> 200]], {PlotRange, ImageSize}], {{{-1., 1.}, {-2., 2.}}, 200}, TestID -> "SectionPlot-Options"];
VerificationTest[Head /@ {PoincareReturnMapPlot[$o[[1]]], PoincareDiscriminantPlot[hh[1/8]], PoincareChaosPlot[$ci, "SALI"], PoincareChaosPlot[$ci], PoincareOrbitReport[$o[[1]], {$ci}]}, {Graphics, Graphics, Graphics, Graphics, Framed}, SameTest -> (Length[#1] == 5 && FreeQ[#1, Failure | PoincareReturnMapPlot | PoincareDiscriminantPlot | PoincareChaosPlot | PoincareOrbitReport] &), TestID -> "Plots-Heads"];
VerificationTest[Module[{n = count}, PoincareSectionPlot[$o, $po]; PoincareReturnMapPlot[$o[[1]]]; PoincareDiscriminantPlot[hh[1/8]]; PoincareChaosPlot[$ci]; PoincareOrbitReport[$o[[1]]]; count - n], 0, TestID -> "Plots-DoNotIntegrate"];
(* the boundary of the region is H(0, y, 0, py) = E *)
VerificationTest[Max[Abs[Map[#[[2]]^2/2 + #[[1]]^2/2 - #[[1]]^3/3 - 1/8 &, Flatten[Cases[EChanLopez`PoincareSectionTools`Visualization`Plots`regionPrimitives[hh[1/8], {{-0.6, 0.8}, {-0.6, 0.6}}], Line[l_] :> l, Infinity], 1]]]] < 10^-3, True, TestID -> "Region-Boundary"];
(* a strictly convex fibre: the boundary is Sqrt[1 + py^2] + y^2 = E, and it is found in less time than a Dynamic waits *)
$rel = PoincareSystem[{x'[t] == px[t]/Sqrt[1 + px[t]^2 + py[t]^2], px'[t] == -x[t], y'[t] == py[t]/Sqrt[1 + px[t]^2 + py[t]^2], py'[t] == -2 y[t]}, Sqrt[1 + px[t]^2 + py[t]^2] + x[t]^2/2 + y[t]^2, 2, t, x[t], {y[t], py[t]}];
VerificationTest[Module[{s, g}, {s, g} = AbsoluteTiming[EChanLopez`PoincareSectionTools`Visualization`Plots`regionPrimitives[$rel, {{-1.2, 1.2}, {-2., 2.}}]];
    {s < 5, With[{l = Flatten[Cases[g, Line[p_] :> p, Infinity], 1]}, l =!= {} && Max[Abs[Map[Sqrt[1 + #[[2]]^2] + #[[1]]^2 - 2 &, l]]] < 2*10^-3]}], {True, True}, TestID -> "Region-ConvexFibre"];
(* with y > 0 as a condition, its boundary is the line y = 0 *)
VerificationTest[With[{l = Flatten[Cases[EChanLopez`PoincareSectionTools`Visualization`Plots`conditionPrimitives[hh[1/8, {y[t], py[t]}, "SectionCondition" -> y[t] > 0], {{-0.6, 0.8}, {-0.6, 0.6}}], Line[l_] :> l, Infinity], 1]}, l =!= {} && Max[Abs[l[[All, 1]]]] < 10^-6], True, TestID -> "Condition-Boundary"];
VerificationTest[PoincareSectionPlot[{$o[[1]], orbit1}], Failure["same", _], {PoincareSectionPlot::same}, SameTest -> MatchQ, TestID -> "SectionPlot-DifferentSystems"];
VerificationTest[PoincareChaosPlot[$ci, "FLI"], _Failure, {PoincareChaosPlot::name}, SameTest -> MatchQ, TestID -> "ChaosPlot-Unknown"];

VerificationTest[Developer`PackedArrayQ[PoincareOrbit[hh[1/8], {0.1, 0.05}, 50]["Section"]], True, TestID -> "Section-PackedForTheFrontEnd"];

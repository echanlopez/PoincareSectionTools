(* ::Package:: *)
(* Plots: graphics from data that already exist. Nothing here integrates. Orbits are drawn with one Point primitive each,
   not with ListPlot, which keeps memory for every call and takes about a hundred times longer. *)

BeginPackage["EChanLopez`PoincareSectionTools`Visualization`Plots`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`", "EChanLopez`PoincareSectionTools`Core`Fibre`",
   "EChanLopez`PoincareSectionTools`Core`OrbitData`", "EChanLopez`PoincareSectionTools`Geometry`AdmissibleRegion`", "EChanLopez`PoincareSectionTools`Geometry`Discriminant`",
   "EChanLopez`PoincareSectionTools`PeriodicOrbits`Stability`", "EChanLopez`PoincareSectionTools`Persistence`Project`"}];

{orbitPrimitives, regionPrimitives, conditionPrimitives, periodicPrimitives, discriminantPrimitives, orbitColor, plotRangeFor, chaosPanel, $ink, $accent, $muted};

Begin["`Private`"];

$ink = RGBColor[0.122, 0.165, 0.216]; $accent = RGBColor[0.055, 0.486, 0.525]; $muted = GrayLevel[0.45];
$colors = {RGBColor[0.16, 0.38, 0.67], RGBColor[0.85, 0.37, 0.05], RGBColor[0.05, 0.52, 0.45], RGBColor[0.72, 0.16, 0.35], RGBColor[0.43, 0.31, 0.65], RGBColor[0.55, 0.42, 0.06],
   RGBColor[0.13, 0.55, 0.75], RGBColor[0.36, 0.5, 0.13], RGBColor[0.62, 0.3, 0.16], RGBColor[0.35, 0.38, 0.44]};
orbitColor[n_Integer] := $colors[[Mod[n, Length[$colors], 1]]];

frame[labels_] := {Frame -> True, FrameLabel -> Map[Style[#, 12, $ink] &, labels], FrameStyle -> Directive[GrayLevel[0.35], 10], PlotRangeClipping -> True, AspectRatio -> 1, ImageSize -> 380, Background -> White};
graphicsOptions[o_] := FilterRules[Normal[o], Options[Graphics]];
styleOf[Automatic] := AbsolutePointSize[1.6];
styleOf[s_] := Directive[AbsolutePointSize[1.6], s];

(* ---- primitives ---- *)
orbitPrimitives[orbit_, color_] := With[{p = orbit["Section"]}, If[p === {}, {}, {color, Point[p]}]];

$regions = <||>;
(* boundary of the admissible region: a level curve where the fibre has one well, otherwise the edge of a grid *)
regionPrimitives[sys_, range_] := bounded[$regions, {sys["ID"], range, "Region"}, 64, region[sys, range]];
region[sys_, range_] := Module[{k = 121, g, u, v, m = fibreModel[sys], data},
  data[f_] := Table[{u, v, f[u, v]}, {u, Subdivide[range[[1, 1]], range[[1, 2]], k - 1]}, {v, Subdivide[range[[2, 1]], range[[2, 2]], k - 1]}];
  Switch[m["Class"],
    "OddDegree", {},
    "CoerciveQuadratic" | "ConvexCoercive",
      (* the minimum over the fibre works on arrays: point by point it takes seconds, more than a Dynamic can wait *)
      level[If[m["Class"] === "ConvexCoercive", g = N[Tuples[Map[Subdivide[#[[1]], #[[2]], k - 1] &, range]]]; Append[Transpose[g], convexMinimum[sys, g[[All, 1]], g[[All, 2]]][[2]]] // Transpose,
         Flatten[data[leastEnergyMargin[sys]], 1]], 0],
    _, g = admissibilityGrid[sys, range, k];
      If[Min[g] == Max[g], {}, level[Flatten[MapIndexed[{range[[1, 1]] + (#2[[2]] - 1) (range[[1, 2]] - range[[1, 1]])/(k - 1), range[[2, 1]] + (#2[[1]] - 1) (range[[2, 2]] - range[[2, 1]])/(k - 1), N[#1]} &, g, {2}], 1], 0.5]]]];
leastEnergyMargin[sys_] := Module[{m = fibreModel[sys], c}, c = CoefficientList[m["Expression"], W]; With[{e = N[c[[1]] - c[[2]]^2/(4 c[[3]])] /. {\[FormalU] -> #1, \[FormalV] -> #2}}, Function[e]]];
level[data_, c_] := With[{d = Select[data, VectorQ[#, realQ] &]}, If[Length[d] < 9 || ! Min[d[[All, 3]]] < c < Max[d[[All, 3]]], {}, Cases[Normal[ListContourPlot[d, Contours -> {c}, ContourShading -> None, PlotRange -> All]], Line[l_] :> Line[l], Infinity]]];

(* curves where an inequality of the section condition changes sign on the energy surface *)
conditionPrimitives[sys_, range_] := bounded[$regions, {sys["ID"], range, "Condition"}, 64, If[sys["SectionCondition"] === True, {}, conditionCurves[sys, range]]];
conditionCurves[sys_, range_] := Module[{lift = sys["Lift"] /. \[FormalW] -> W, fs, h},
  fs = Cases[{sys["SectionCondition"]}, (Greater | Less | GreaterEqual | LessEqual)[a_, b_] :> a - b, Infinity] /. Thread[zs -> lift];
  h = (sys["Hamiltonian"] /. Thread[zs -> lift]) - sys["Energy"];
  Flatten[Map[Function[f, Module[{s},
      s = If[FreeQ[f, W], f, With[{r = Quiet[TimeConstrained[Solve[f == 0, W], 5, {}]]}, If[Length[r] == 1 && FreeQ[r, ConditionalExpression | C], h /. First[r], 0]]];
      If[FreeQ[s, \[FormalU] | \[FormalV]], {}, With[{e = N[s] /. {\[FormalU] -> #1, \[FormalV] -> #2}}, Module[{g = Function[e]},
          level[Flatten[Table[{a, b, g[a, b]}, {a, Subdivide[range[[1, 1]], range[[1, 2]], 80]}, {b, Subdivide[range[[2, 1]], range[[2, 2]], 80]}], 1], 0]]]]]], fs], 1]];
regionLayer[sys_, range_] := {{Directive[$ink, AbsoluteThickness[1], AbsoluteDashing[{4, 3}]], regionPrimitives[sys, range]}, {Directive[GrayLevel[0.55], AbsoluteThickness[1]], conditionPrimitives[sys, range]}};

$stable = RGBColor[0.13, 0.55, 0.27]; $unstable = RGBColor[0.8, 0.15, 0.17]; $marginal = RGBColor[0.9, 0.55, 0.05];
periodicPrimitives[porbits_] := Map[Function[p, Module[{pts = wrap[p["System"], p["Points"]], c = Switch[p["LinearStability"], "LinearlyStable", $stable, "Unstable", $unstable, _, $marginal]},
     If[p["LinearStability"] === "Unstable", {AbsoluteThickness[1.6], c, Map[Inset[Graphics[{c, AbsoluteThickness[1.8], Line[{{-1, -1}, {1, 1}}], Line[{{-1, 1}, {1, -1}}]}, ImageSize -> 9], #] &, pts]}, {White, AbsolutePointSize[8], Point[pts], c, AbsolutePointSize[5.5], Point[pts]}]]], porbits];

roleColor[r_] := Switch[r, "AdmissibilityBoundary", RGBColor[0.13, 0.4, 0.75], "InteriorDiscriminant" | "InteriorIsolatedPoint", RGBColor[0.85, 0.33, 0.1], _, GrayLevel[0.45]];
discriminantPrimitives[d_] := bounded[$regions, {d["Provenance"]["System"], d["Range"], "Discriminant"}, 64, {AbsoluteThickness[2],
    Map[Function[c, If[c["Kind"] =!= "Curve", {}, {roleColor[First[Keys[ReverseSort[KeyDrop[c["Roles"], "NearSingularPoint"]]], ""]], If[KeyExistsQ[c, "Lines"], Map[Line, c["Lines"]], curve[c, d["Range"]]]}]], d["Components"]],
    AbsolutePointSize[7], Map[{roleColor[#["Role"]], Point[#["Point"]]} &, d["SpecialPoints"]], If[d["GridPoints"] === {}, {}, {roleColor[""], AbsolutePointSize[1.5], Point[d["GridPoints"]]}]}];
curve[c_, r_] := Cases[Normal[ContourPlot[Evaluate[c["Factor"] == 0], Evaluate[{\[FormalU], Sequence @@ r[[1]]}], Evaluate[{\[FormalV], Sequence @@ r[[2]]}], PlotPoints -> 40, RegionFunction -> Function[{a, b}, TrueQ[c["Piece"] /. {\[FormalU] -> a, \[FormalV] -> b}]]]], _Line, Infinity];

(* the range of a plot: the usual one or, if the region is not bounded, the box of the points *)
plotRangeFor[sys_, points_, given_ : Automatic] := Module[{r},
  If[rangeQ[given], Return[N[given]]];
  If[rangeQ[sys["ProjectionRange"]], Return[N[sys["ProjectionRange"]]]];
  r = admissibleRegion[sys]["Range"];
  If[rangeQ[r], Return[r]];
  If[Length[points] >= 2, r = CoordinateBounds[points, Scaled[0.06]]; If[rangeQ[r], Return[r]]];
  MapThread[If[#1 === None, {-1., 1.}, {-#1, #1}/2.] &, {periodsOf[sys]}]];

(* ---- section ---- *)
Options[PoincareSectionPlot] = Join[{"Region" -> True, "ProjectionRange" -> Automatic, PlotStyle -> Automatic}, Options[Graphics]];
defineObjectMessages[PoincareSectionPlot];
defineMessages[PoincareSectionPlot, {"porbits" -> "`1` must be a list of periodic orbits.", "same" -> "The orbits belong to different systems."}];
PoincareSectionPlot[a_, opts : OptionsPattern[]] := sectionPlot[a, {}, Flatten[{opts}]];
PoincareSectionPlot[a_, p : (_List | KeyValuePattern["Type" -> "PoincarePeriodicOrbits"]), opts : OptionsPattern[]] := sectionPlot[a, Flatten[{p}], Flatten[{opts}]];
sectionPlot[a_, porbits0_, opts_] := catchFor[PoincareSectionPlot, Module[{o, orbits, sys, pts, range, porbits = Flatten[porbits0 /. r : <|___, "Type" -> "PoincarePeriodicOrbits", ___|> :> r["Orbits"]]},
   checkOptions[PoincareSectionPlot, opts]; o = optionValues[PoincareSectionPlot, opts];
   orbits = Which[projectQ[a], a["Orbits"], orbitQ[a], {a}, True, a];
   If[! (ListQ[orbits] && AllTrue[orbits, orbitQ] && (orbits =!= {} || projectQ[a])), fail["orbit", {Short[a]}]];
   If[! AllTrue[porbits, periodicOrbitQ], fail["porbits", {Short[porbits]}]];
   require[BooleanQ[o["Region"]], "Region", o["Region"]];
   sys = If[projectQ[a], a["System"], First[orbits]["System"]];
   If[! AllTrue[orbits, #["System"]["ID"] === sys["ID"] &], fail["same"]];
   pts = Join @@ Map[#["Section"] &, orbits];
   range = plotRangeFor[sys, pts, o["ProjectionRange"]];
   Graphics[{If[o["Region"], regionLayer[sys, range], {}], styleOf[o[PlotStyle]], MapIndexed[If[#1["Section"] === {}, {}, If[o[PlotStyle] === Automatic, orbitPrimitives[#1, orbitColor[First[#2]]], Point[#1["Section"]]]] &, orbits], periodicPrimitives[porbits]},
     Sequence @@ FilterRules[opts, Options[Graphics]], PlotRange -> range, Sequence @@ frame[Most[sys["Labels"]]]]]];

(* ---- return map ---- the iterates coloured by their order, and arrows from the first points to their images *)
Options[PoincareReturnMapPlot] = Join[{PlotStyle -> Automatic}, Options[Graphics]];
defineObjectMessages[PoincareReturnMapPlot];
PoincareReturnMapPlot[sys_?systemQ, orbit_, opts : OptionsPattern[]] := forOrbits[PoincareReturnMapPlot, sys, orbit, mapPlot[{opts}]];
PoincareReturnMapPlot[orbit_, opts : OptionsPattern[]] := forOrbits[PoincareReturnMapPlot, None, orbit, mapPlot[{opts}]];
mapPlot[opts_][orbit_] := Module[{o, p = orbit["ReturnMapPoints"], n, m, range}, checkOptions[PoincareReturnMapPlot, opts]; o = optionValues[PoincareReturnMapPlot, opts];
  n = Length[p]; m = Min[n - 1, 8]; range = With[{r = CoordinateBounds[p, Scaled[0.08]]}, If[rangeQ[r], r, Map[Mean[#] + {-1, 1} &, r]]];
  Graphics[{styleOf[o[PlotStyle]], AbsolutePointSize[2.5], If[o[PlotStyle] === Automatic, Point[p, VertexColors -> Map[Blend[{RGBColor[0.75, 0.84, 0.93], RGBColor[0.05, 0.2, 0.45]}, #] &, Subdivide[0., 1., Max[n - 1, 1]][[;; n]]]], Point[p]],
     {$colors[[2]], Arrowheads[0.025], AbsoluteThickness[1], Table[If[Norm[p[[i + 1]] - p[[i]]] == 0, Nothing, {Arrow[p[[{i, i + 1}]]], Text[Style[i - 1, 9, $ink], p[[i]], {-1.6, -1.2}]}], {i, m}]}},
    Sequence @@ FilterRules[opts, Options[Graphics]], PlotRange -> range, Sequence @@ frame[Most[orbit["System"]["Labels"]]]]];

(* ---- discriminant ---- *)
Options[PoincareDiscriminantPlot] = Join[{"Region" -> True}, Options[Graphics]];
defineObjectMessages[PoincareDiscriminantPlot];
defineMessages[PoincareDiscriminantPlot, {"disc" -> "`1` must be a PoincareSystem or the result of PoincareDiscriminant."}];
PoincareDiscriminantPlot[sys_?systemQ, opts : OptionsPattern[]] := With[{d = PoincareDiscriminant[sys]}, If[AssociationQ[d], discriminantPlot[d, sys, {opts}], d]];
PoincareDiscriminantPlot[d_, opts : OptionsPattern[]] := catchFor[PoincareDiscriminantPlot, If[! (AssociationQ[d] && Lookup[d, "Type"] === "PoincareDiscriminant"), fail["disc", {Short[d]}]]; discriminantPlot[d, d["System"], {opts}]];
discriminantPlot[d_, sys_, opts_] := (checkOptions[PoincareDiscriminantPlot, opts];
   Graphics[{If[optionValues[PoincareDiscriminantPlot, opts]["Region"], regionLayer[sys, d["Range"]], {}], discriminantPrimitives[d]}, Sequence @@ FilterRules[opts, Options[Graphics]], PlotRange -> d["Range"], Sequence @@ frame[Most[sys["Labels"]]]]);

(* ---- chaos ---- *)
$series = <|"LyapunovExponent" -> {"finite-time Lyapunov exponent", False}, "MEGNO" -> {"mean MEGNO", False}, "SALI" -> {"SALI", True}, "GALI" -> {"GALI", True}|>;
Options[PoincareChaosPlot] = Options[ListLinePlot];
defineObjectMessages[PoincareChaosPlot];
defineMessages[PoincareChaosPlot, {"ind" -> "`1` must be the result of PoincareChaosIndicators.", "name" -> "The indicator `1` is not in the result; use one of `2`."}];
available[r_] := Select[Keys[$series], AssociationQ[Lookup[r, #]] &];
checkIndicators[r_] := If[! (AssociationQ[r] && Lookup[r, "Type"] === "PoincareChaosIndicators" && available[r] =!= {}), fail["ind", {Short[r]}]];
PoincareChaosPlot[r_, opts : OptionsPattern[]] := catchFor[PoincareChaosPlot, checkIndicators[r]; GraphicsGrid[Partition[Map[chaosPanel[r, #, {opts}] &, available[r]], UpTo[2]], ImageSize -> 640, Spacings -> {20, 12}]];
PoincareChaosPlot[r_, name_String, opts : OptionsPattern[]] := catchFor[PoincareChaosPlot, checkIndicators[r]; If[! MemberQ[available[r], name], fail["name", {name, available[r]}]]; chaosPanel[r, name, {opts}]];
chaosPanel[r_, name_, opts_] := Module[{x = r[name], data, keys = None, log = $series[name][[2]]},
  data = Switch[name, "LyapunovExponent", {x["FiniteTime"]}, "MEGNO", {x["MeanSeries"]}, "SALI", {x["Series"]}, "GALI", keys = {"k = 2", "k = 3", "k = 4"}; Map[x[#]["Series"] &, {2, 3, 4}]];
  (* zero has no logarithm; the indices reach it when the vectors align to machine precision *)
  If[log, data = Map[Select[#, #[[2]] > 0 &] &, data]];
  ListLinePlot[data, Sequence @@ opts, PlotStyle -> Map[Directive[#, AbsoluteThickness[1.6]] &, $colors[[{1, 2, 3}]]], PlotLegends -> If[keys === None, None, Placed[LineLegend[keys, LegendLayout -> "Row"], Above]], ScalingFunctions -> If[log, {None, "Log"}, None],
    Frame -> True, Axes -> False, FrameLabel -> {Style["t", 11, $ink], Style[$series[name][[1]], 11, $ink]}, FrameStyle -> Directive[GrayLevel[0.35], 9], PlotRange -> All, ImageSize -> 310, ImagePadding -> {{62, 10}, {44, 8}}, Background -> White]];

(* ---- continuation ---- *)
Options[PoincareEnergyContinuationPlot] = Options[ListLinePlot];
defineObjectMessages[PoincareEnergyContinuationPlot];
defineMessages[PoincareEnergyContinuationPlot, {"cont" -> "`1` must be the result of PoincareEnergyContinuation."}];
PoincareEnergyContinuationPlot[c_, opts : OptionsPattern[]] := catchFor[PoincareEnergyContinuationPlot, Module[{e, tr, crit},
   If[! (AssociationQ[c] && Lookup[c, "Type"] === "PoincareEnergyContinuation"), fail["cont", {Short[c]}]];
   e = N[c["Energies"]]; tr = c["Traces"]; crit = Select[c["CriticalPoints"], NumericQ[#["Energy"]] &];
   ListLinePlot[Transpose[{e, tr}], opts, PlotStyle -> Directive[$colors[[1]], AbsoluteThickness[1.8]], Frame -> True, Axes -> False, GridLines -> {None, {-2, -1, 0, 2}}, GridLinesStyle -> Directive[GrayLevel[0.75], Dashed], FrameStyle -> Directive[GrayLevel[0.35], 10],
     FrameLabel -> {Style["energy", 12, $ink], Style["trace of the monodromy matrix", 12, $ink]}, PlotRange -> {All, MinMax[Join[tr, {-2, 2}]] + {-0.3, 0.3}}, ImageSize -> 420, Background -> White,
     Epilog -> Map[{White, AbsolutePointSize[9], Point[{#["Energy"], #["CriticalTrace"]}], $colors[[2]], AbsolutePointSize[6], Point[{#["Energy"], #["CriticalTrace"]}]} &, crit]]]];

End[];
EndPackage[];

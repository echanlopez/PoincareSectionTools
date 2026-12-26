(* ::Package:: *)
(* Recurrence: statistics of the stored points of the section and of the return map. Nothing is integrated. *)

BeginPackage["EChanLopez`PoincareSectionTools`Analysis`Recurrence`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`",
   "EChanLopez`PoincareSectionTools`Core`OrbitData`", "EChanLopez`PoincareSectionTools`Geometry`AdmissibleRegion`"}];

{rotation, occupiedBoxes, fillFraction};

Begin["`Private`"];

Options[PoincareRecurrenceStatistics] = {"RecurrenceRadius" -> 0.02, "TheilerWindow" -> 0, "ProjectionRange" -> Automatic};
Options[PoincareBoxCountingDimension] = {"BoxScales" -> Automatic, "ProjectionRange" -> Automatic};
Options[PoincareFillFraction] = {"BoxScale" -> Automatic, "ProjectionRange" -> Automatic};
Scan[defineObjectMessages, {PoincareRecurrenceStatistics, PoincareRotationNumber, PoincareBoxCountingDimension, PoincareFillFraction}];

Scan[Function[head,
   head[sys_?systemQ, orbit_, opts : OptionsPattern[]] := forOrbits[head, sys, orbit, run[head, {opts}]];
   head[orbit_, opts : OptionsPattern[]] := forOrbits[head, None, orbit, run[head, {opts}]]],
  {PoincareRecurrenceStatistics, PoincareBoxCountingDimension, PoincareFillFraction}];
run[head_, opts_][orbit_] := Module[{o}, checkOptions[head, opts]; o = optionValues[head, opts];
  Append[analyse[head, orbit, o], "Provenance" -> provenance[orbit, o]]];
result[head_, status_, rel_, a_] := Join[<|"Type" -> SymbolName[head], "Status" -> status, "Reliability" -> rel|>, a];
missing[keys_] := AssociationMap[Missing["TooFewPoints"] &, keys];

(* fraction of the pairs of points closer than the radius; pairs with |i - j| <= window are excluded (Theiler, 1986) *)
analyse[h : PoincareRecurrenceStatistics, orbit_, o_] := Module[{p = orbit["ReturnMapPoints"], n, range, eps, m = o["TheilerWindow"], close, pairs},
  require[realQ[o["RecurrenceRadius"]] && o["RecurrenceRadius"] > 0, "RecurrenceRadius", o["RecurrenceRadius"]];
  require[IntegerQ[m] && m >= 0, "TheilerWindow", m];
  range = projectionRange[orbit["System"], o["ProjectionRange"]]; eps = o["RecurrenceRadius"] Max[range[[All, 2]] - range[[All, 1]]]; n = Length[p];
  pairs = (n - m) (n - m - 1)/2;
  If[n < 3 || n - m < 2, Return[Join[result[h, "TooFewPoints", "Undetermined", <|"Points" -> n, "Radius" -> eps|>], missing[{"RecurrenceRate", "ReturnTimeStatistics"}]]]];
  p = N[p];
  close = Sum[Total[UnitStep[eps^2 - Total[wrap[orbit["System"], Drop[p, k] - Drop[p, -k]]^2, {2}]]], {k, m + 1, n - 1}];
  result[h, "Computed", "Estimated", <|"Points" -> n, "Radius" -> eps, "RecurrenceRate" -> N[close/pairs], "ReturnTimeStatistics" -> orbit["ReturnTimeStatistics"]|>]];

(* mean increment of the angle around a centre, over 2 Pi; it is a rotation number when all increments have one sign *)
rotation[p_, c_] := Module[{d},
  If[Length[p] < 3 || AnyTrue[p, Norm[# - c] < 10^-12 &], Return[missing[{"RotationNumber", "Monotone", "StandardError"}]]];
  d = Mod[Differences[Map[ArcTan @@ (# - c) &, N[p]]] + Pi, 2 Pi] - Pi;
  <|"RotationNumber" -> Mean[d]/(2 Pi), "Monotone" -> (Max[d] < 0 || Min[d] > 0), "StandardError" -> StandardDeviation[d]/(2 Pi Sqrt[Length[d]])|>];
PoincareRotationNumber[sys_?systemQ, orbit_, center : ({_, _} | Automatic) : Automatic] := forOrbits[PoincareRotationNumber, sys, orbit, rotationOf[center]];
PoincareRotationNumber[orbit_, center : ({_, _} | Automatic) : Automatic] := forOrbits[PoincareRotationNumber, None, orbit, rotationOf[center]];
rotationOf[center_][orbit_] := Module[{p = orbit["ReturnMapPoints"], c, r},
  If[center =!= Automatic && ! realVectorQ[center, 2], fail["point", {center}]];
  c = If[center === Automatic, Mean[N[p]], N[center]]; r = rotation[p, c];
  Append[result[PoincareRotationNumber, If[MissingQ[r["RotationNumber"]], "TooFewPoints", "Computed"], If[TrueQ[r["Monotone"]], "Estimated", "Undetermined"], Join[<|"Center" -> c, "CenterSource" -> If[center === Automatic, "Centroid", "Given"]|>, r]], "Provenance" -> provenance[orbit]]];

(* ---- square boxes of side size/2^k, where size is the longer side of the range ---- *)
occupiedBoxes[p_, range_, k_] := DeleteDuplicates[Floor[Transpose[(Transpose[N[p]] - range[[All, 1]])/(Max[range[[All, 2]] - range[[All, 1]]]/2^k)]]];
(* on the finest scale a two-dimensional set still has about four points in each box *)
finest[n_] := Max[3, Floor[Log2[n]/2]];

analyse[h : PoincareBoxCountingDimension, orbit_, o_] := Module[{p = orbit["Section"], range, ks, counts, size},
  require[o["BoxScales"] === Automatic || (VectorQ[o["BoxScales"], IntegerQ[#] && # >= 0 &] && Length[Union[o["BoxScales"]]] >= 2), "BoxScales", o["BoxScales"]];
  If[Length[p] < 20, Return[result[h, "TooFewPoints", "Undetermined", Join[<|"Points" -> Length[p]|>, missing[{"Dimension", "BoxSizes", "BoxCounts"}]]]]];
  range = projectionRange[orbit["System"], o["ProjectionRange"]]; size = Max[range[[All, 2]] - range[[All, 1]]];
  ks = If[o["BoxScales"] === Automatic, Range[finest[Length[p]]], Union[o["BoxScales"]]];
  counts = Map[Length[occupiedBoxes[p, range, #]] &, ks];
  (* below 4096 points the slope still depends on the number of points *)
  result[h, "Computed", If[Length[p] >= 4096, "Estimated", "Undetermined"], <|"Points" -> Length[p], "Dimension" -> Last[LeastSquares[Transpose[{ConstantArray[1., Length[ks]], ks Log[2.]}], Log[N[counts]]]], "BoxSizes" -> size/2.^ks, "BoxCounts" -> counts|>]];

(* D3: occupied boxes and boxes of the region are counted on the same lattice of square boxes *)
analyse[h : PoincareFillFraction, orbit_, o_] := Module[{p = orbit["Section"], range, k},
  require[o["BoxScale"] === Automatic || (IntegerQ[o["BoxScale"]] && o["BoxScale"] >= 0), "BoxScale", o["BoxScale"]];
  If[Length[p] < 20, Return[result[h, "TooFewPoints", "Undetermined", Join[<|"Points" -> Length[p]|>, missing[{"FillFraction", "BoxScale", "OccupiedBoxes", "RegionBoxes"}]]]]];
  range = projectionRange[orbit["System"], o["ProjectionRange"]];
  k = If[o["BoxScale"] === Automatic, finest[Length[p]], o["BoxScale"]];
  result[h, "Computed", "Estimated", Prepend[fillFraction[p, range, k, admissibility[orbit["System"], #] == 1 &], "Points" -> Length[p]]]];
fillFraction[p_, range_, k_, admissibleQ_] := Module[{occ = occupiedBoxes[p, range, k], side = Max[range[[All, 2]] - range[[All, 1]]]/2^k, cells, region},
  cells = Tuples[Map[Range[0, Ceiling[(#[[2]] - #[[1]])/side - 10^-9] - 1] &, range]];
  (* a box belongs to the region if its centre does, or if the orbit visits it *)
  region = Union[Select[cells, admissibleQ[range[[All, 1]] + side (# + 1/2)] &], occ];
  <|"FillFraction" -> N[Length[occ]/Length[region]], "BoxScale" -> k, "OccupiedBoxes" -> Length[occ], "RegionBoxes" -> Length[region]|>];

End[];
EndPackage[];

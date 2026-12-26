(* ::Package:: *)
(* Panel: the parts of the interactive panel, as functions of the project identifier and the state of the view. All
   areas have a fixed size, so the panel measures the same with 1 and with 500 orbits. *)

BeginPackage["EChanLopez`PoincareSectionTools`Interface`Panel`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`", "EChanLopez`PoincareSectionTools`Core`OrbitData`",
   "EChanLopez`PoincareSectionTools`Persistence`Project`", "EChanLopez`PoincareSectionTools`Visualization`Plots`", "EChanLopez`PoincareSectionTools`Visualization`OrbitReport`", "EChanLopez`PoincareSectionTools`Interface`Store`"}];

{sizes, strip, box, small, button, blockLayer, overlayLayer, backgroundLayer, extraLayer, orbitTab, pointsTab, resultsTab, rootsTab, header, statusLine, pages, $layerCount, resetLayerCount};

Begin["`Private`"];

(* points of the screen: {width, height, plot width, inspector width, rows of the list} *)
sizes["Standard"] := <|"Width" -> 860, "Height" -> 424, "Plot" -> 548, "Inspector" -> 304, "Rows" -> 12|>;
sizes["Compact"] := <|"Width" -> 704, "Height" -> 330, "Plot" -> 420, "Inspector" -> 276, "Rows" -> 8|>;
sizes[Automatic] := With[{a = Quiet["ScreenArea" /. SystemInformation["Devices", "ScreenInformation"][[1]]]}, sizes[If[MatrixQ[a, NumericQ] && (a[[1, 2]] - a[[1, 1]] < 940 || a[[2, 2]] - a[[2, 1]] < 660), "Compact", "Standard"]]];
sizes[s_Association] := s;

$border = RGBColor[0.835, 0.859, 0.882];
small[s_, o___] := txt[s, 9, o];
SetAttributes[button, HoldRest];
button[s_, action_, o___] := Button[small[s], action, o, Appearance -> "Palette", ImageSize -> {Automatic, 22}, FrameMargins -> {{6, 6}, {1, 1}}];
strip[c_, bg_, w_, h_] := Framed[Pane[c, {w - 18, h - 8}, Alignment -> {Left, Center}], Background -> bg, FrameStyle -> If[bg === White, $border, bg], RoundingRadius -> 5, FrameMargins -> {{8, 8}, {3, 3}}];
box[c_, {w_, h_}] := Framed[Pane[c, {w - 14, h - 10}, Alignment -> {Center, Center}], Background -> White, FrameStyle -> $border, RoundingRadius -> 5, FrameMargins -> {{6, 6}, {4, 4}}];

(* ---- layers ---- the counter lets the tests show which layers are evaluated by an action *)
resetLayerCount[] := $layerCount = <|"Background" -> 0, "Orbits" -> 0, "Overlay" -> 0|>;
resetLayerCount[];
count[k_] := $layerCount[k]++;
(* the front end leaves a Dynamic after five seconds and then shows an error in the whole plot. A fibre without a known
   class is studied point by point and can take longer: its boundary is then left out *)
$late = <||>;
regionInTime[s_, range_] := bounded[$late, {s["ID"], range}, 64, TimeConstrained[regionPrimitives[s, range], 4, {}]];
backgroundLayer[id_, range_, layers_] := (count["Background"]; With[{s = current[id]["System"]}, {
     If[MemberQ[layers, "Region"], {Directive[$ink, AbsoluteThickness[1], AbsoluteDashing[{4, 3}]], regionInTime[s, range]}, {}],
     If[MemberQ[layers, "Condition"], {Directive[GrayLevel[0.55], AbsoluteThickness[1]], conditionPrimitives[s, range]}, {}],
     If[MemberQ[layers, "Discriminant"], With[{d = Quiet[PoincareDiscriminant[s, "ProjectionRange" -> range]]}, If[AssociationQ[d], discriminantPrimitives[d], {}]], {}]}]);
blockLayer[id_, k_] := (count["Orbits"]; With[{p = current[id]}, Map[orbitPrimitives[#, orbitColor[ordinal[p, #["ID"]]]] &, blockOf[id, k, 20]]]);
overlayLayer[id_, sel_, drag_, layers_] := (count["Overlay"]; With[{o = orbitAt[id, sel]}, {
     If[o === None || o["Section"] === {}, {}, {Black, AbsolutePointSize[3.2], Point[o["Section"]], White, AbsolutePointSize[8], Point[o["ReturnMapPoints"][[1]]], RGBColor[0.85, 0.2, 0.1], AbsolutePointSize[5], Point[o["ReturnMapPoints"][[1]]]}],
     If[MemberQ[layers, "Periodic"], periodicPrimitives[foundOrbits[id]], {}],
     If[MatrixQ[drag, NumericQ], {EdgeForm[{$accent, AbsoluteThickness[1], AbsoluteDashing[{4, 3}]}], FaceForm[Directive[$accent, Opacity[0.1]]], Rectangle @@ Transpose[Map[Sort, Transpose[drag]]]}, {}]}]);
foundOrbits[id_] := With[{p = current[id]}, Join @@ Map[With[{r = getResult[p, #, "PoincarePeriodicOrbits"]}, If[AssociationQ[r], r["Orbits"], {}]] &, p["Orbits"]]];

(* ---- header and status ---- *)
header[p_, sys_] := Row[{txt["Poincar\[EAcute] Section Explorer", 12, Bold, White], Spacer[14], small[p, GrayLevel[0.85]], Spacer[14],
    small[Row[{"E = ", If[MachineNumberQ[sys["Energy"]], ToString[NumberForm[sys["Energy"], 6]], ToString[sys["Energy"], InputForm]], "    \[CapitalSigma]: ", StringReplace[sys["Labels"][[3]], "==" -> "="], "    (", Row[Most[sys["Labels"]], ", "], ")"}], GrayLevel[0.85]]}];
statusLine[id_, sel_, queue_, note_] := small[StringJoin[ToString[orbitCount[id]], If[orbitCount[id] === 1, " orbit", " orbits"], If[IntegerQ[sel] && 0 < sel <= orbitCount[id], "  \[CenterDot]  selected " <> ToString[sel], ""],
     Switch[Length[queue], 0, "", 1, "  \[CenterDot]  integrating\[Ellipsis]", _, "  \[CenterDot]  integrating, " <> ToString[Length[queue] - 1] <> " waiting"], If[note === "", "", "  \[CenterDot]  " <> clip[note, 90]]], $muted];
clip[s_String, n_] := If[StringLength[s] > n, StringTake[s, n - 1] <> "\[Ellipsis]", s];

(* ---- inspector ---- *)
kv[a_, b_] := {small[a, $muted], small[b, $ink, Bold]};
grid[rows_] := Grid[rows, Alignment -> Left, Spacings -> {1.4, 0.5}];
orbitTab[id_, sel_] := With[{o = orbitAt[id, sel]}, If[o === None, small["Click inside the region to add an orbit. Shift+click selects one.", $muted],
    With[{v = o["System"]["Variables"], z = o["InitialState"]}, grid[Join[{kv["Orbit", Row[{sel, " of ", orbitCount[id]}]], kv["Status", o["Status"]], kv["Crossings", Length[o["Section"]]], kv["Final time", number[o["FinalTime"]]], kv["Energy error", number[o["EnergyError"], 3]], kv["Reliability", o["Reliability"]],
         kv["Direction", If[o["InitialSectionRate"] > 0, "forward", "backward"]]}, MapThread[kv[#1, number[#2, 7]] &, {v, z}]]]]]];
pages[id_, rows_] := Max[1, Ceiling[orbitCount[id]/rows]];
pointsTab[id_, page_, rows_] := Module[{os = current[id]["Orbits"], l = Map[clip[#, 11] &, Most[current[id]["System"]["Labels"]]], m = (page - 1) rows},
  Grid[Prepend[Table[If[i <= Length[os], With[{o = os[[i]]}, {small[i, Bold, orbitColor[ordinal[current[id], o["ID"]]]], small[number[o["ProjectionPoint"][[1]], 5]], small[number[o["ProjectionPoint"][[2]], 5]], small[Length[o["Section"]]]}], Map[small, {"", "", "", ""}]], {i, m + 1, m + rows}],
     Map[small[#, Bold, $ink] &, {"#", l[[1]], l[[2]], "crossings"}]], Alignment -> Right, Spacings -> {1.6, 0.42}, Dividers -> {False, {2 -> $border}}]];
resultsTab[id_, sel_] := Module[{p = current[id], o = orbitAt[id, sel], g, c, per, rows},
  If[o === None, Return[small["Select an orbit to see its results.", $muted]]];
  g[f_, k__] := Module[{r = getResult[p, o, f]}, Fold[If[AssociationQ[#1], Lookup[#1, #2, Missing[]], Missing[]] &, r, {k}]];
  per = g["PoincarePeriodicOrbits", "Orbits"];
  rows = {{"Classification", g["PoincareChaosIndicators", "Classification"]}, {"Lyapunov exponent", g["PoincareChaosIndicators", "LyapunovExponent", "Value"]}, {"Mean MEGNO", g["PoincareChaosIndicators", "MEGNO", "Value"]}, {"SALI", g["PoincareChaosIndicators", "SALI", "Value"]},
    {"Revalidation", g["PoincareOrbitRevalidation", "Verdict"]}, {"Rotation number", g["PoincareRotationNumber", "RotationNumber"]}, {"Recurrence rate", g["PoincareRecurrenceStatistics", "RecurrenceRate"]}, {"Box dimension", g["PoincareBoxCountingDimension", "Dimension"]}, {"Fill fraction", g["PoincareFillFraction", "FillFraction"]},
    {"Periodic orbits", If[ListQ[per], If[per === {}, "none found", Row[Riffle[Map[Row[{"k = ", #["Period"], " ", If[StringQ[#["Classification"]], ToLowerCase[#["Classification"]], ""]}] &, Take[per, UpTo[2]]], ", "]]], per]}};
  grid[Map[{small[#[[1]], $muted], If[MissingQ[#[[2]]], small["not computed", GrayLevel[0.65]], small[If[NumericQ[#[[2]]], number[#[[2]], 5], #[[2]]], $ink, Bold]]} &, rows]]];
SetAttributes[rootsTab, HoldRest];
rootsTab[rec_, choose_] := If[! AssociationQ[rec], small["When a click has several lifts, they appear here.", $muted],
   Column[{small[Row[{"Lifts of (", Row[Map[number[#, 4] &, rec["ProjectionPoint"]], ", "], ")"}], $ink, Bold],
      Grid[Prepend[MapIndexed[Function[{i, n}, With[{r = rec["Candidates"][[i]], k = First[n]}, {small[k], small[number[r["Value"], 6]], small[r["Branch"]], button["Add", choose[{r["Branch"], k}], Method -> "Queued"]}]], Take[rec["CompatibleCandidates"], UpTo[8]]], Map[small[#, $muted] &, {"#", "value", "branch", ""}]], Alignment -> Left, Spacings -> {1.4, 0.4}]}, Spacings -> 0.8]];

End[];
EndPackage[];

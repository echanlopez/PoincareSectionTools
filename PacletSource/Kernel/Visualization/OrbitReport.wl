(* ::Package:: *)
(* OrbitReport: what is known about an orbit, on one page. What has not been computed is shown as such. *)

BeginPackage["EChanLopez`PoincareSectionTools`Visualization`OrbitReport`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`", "EChanLopez`PoincareSectionTools`Core`OrbitData`",
   "EChanLopez`PoincareSectionTools`Persistence`Project`", "EChanLopez`PoincareSectionTools`Visualization`Plots`"}];

{number, txt};

Begin["`Private`"];

Options[PoincareOrbitReport] = {ImageSize -> Automatic};
defineObjectMessages[PoincareOrbitReport];
defineMessages[PoincareOrbitReport, {"results" -> "The results must be a list of associations returned by the functions of the paclet."}];

txt[s_, n_ : 10, o___] := Style[s, n, FontFamily -> "Helvetica", o];
number[x_, d_ : 6] := Which[MissingQ[x], txt["not computed", 10, $muted], ! NumericQ[x], ToString[x], x == 0, "0", Abs[x] < 10^-3 || Abs[x] >= 10^6, ScientificForm[N[x], 3], True, NumberForm[N[x], d]];

$types = {"PoincareChaosIndicators", "PoincarePeriodicOrbits", "PoincareOrbitRevalidation", "PoincareRecurrenceStatistics", "PoincareRotationNumber", "PoincareBoxCountingDimension", "PoincareFillFraction"};
PoincareOrbitReport[p_?projectQ, orbit_, opts : OptionsPattern[]] := make[orbit, Values[KeySelect[p["Results"], Take[#, 2] === {orbit["ID"], orbit["Revision"]} &]], Flatten[{opts}]];
PoincareOrbitReport[orbit_, opts : OptionsPattern[]] := make[orbit, {}, Flatten[{opts}]];
PoincareOrbitReport[orbit_, results_List, opts : OptionsPattern[]] := make[orbit, results, Flatten[{opts}]];
make[orbit_, results_, opts_] := catchFor[PoincareOrbitReport, Module[{o, r},
   checkOptions[PoincareOrbitReport, opts]; o = optionValues[PoincareOrbitReport, opts];
   If[! orbitQ[orbit], fail["orbit", {Short[orbit]}]];
   If[! AllTrue[results, AssociationQ[#] && StringQ[Lookup[#, "Type"]] &], fail["results"]];
   r = Association[Map[#["Type"] -> # &, results]];
   report[orbit, AssociationMap[Lookup[r, #, <||>] &, $types], If[o[ImageSize] === Automatic, 700, o[ImageSize]]]]];

report[o_, r_, width_] := Module[{s = o["System"], get, table, w = width, names},
  get[t_, path__] := Fold[If[AssociationQ[#1], Lookup[#1, #2, Missing[]], Missing[]] &, r[t], {path}];
  names = s["Variables"];
  table[title_, rows_] := Column[{txt[title, 11, Bold, $accent], Grid[Map[{txt[#[[1]], 10, $muted], txt[If[NumericQ[#[[2]]] || MissingQ[#[[2]]], number[#[[2]]], #[[2]]], 10, $ink]} &, rows], Alignment -> Left, Spacings -> {1.5, 0.5}]}, Spacings -> 0.6];
  Framed[Column[{
     txt["Orbit report", 15, Bold, $ink],
     txt[Row[{"energy ", s["Energy"], "    section ", StringReplace[s["Labels"][[3]], "==" -> "="], "    plane (", Row[Most[s["Labels"]], ", "], ")"}], 10, $muted],
     Grid[{{PoincareSectionPlot[o, ImageSize -> 0.47 w],
        Column[{table["Integration", {{"status", o["Status"]}, {"final time", o["FinalTime"]}, {"crossings", Length[o["Times"]]}, {"returns", Length[o["ReturnTimes"]]}, {"energy error", o["EnergyError"]}, {"reliability", o["Reliability"]}}],
          table["Initial state", Transpose[{names, o["InitialState"]}]]}, Spacings -> 1.5]}}, Alignment -> {Left, Top}, Spacings -> {2, 0}],
     Grid[{{table["Chaos", {{"classification", get["PoincareChaosIndicators", "Classification"]}, {"Lyapunov exponent", get["PoincareChaosIndicators", "LyapunovExponent", "Value"]}, {"mean MEGNO", get["PoincareChaosIndicators", "MEGNO", "Value"]}, {"SALI", get["PoincareChaosIndicators", "SALI", "Value"]}}],
        table["Recurrence", {{"rotation number", get["PoincareRotationNumber", "RotationNumber"]}, {"recurrence rate", get["PoincareRecurrenceStatistics", "RecurrenceRate"]}, {"box dimension", get["PoincareBoxCountingDimension", "Dimension"]}, {"fill fraction", get["PoincareFillFraction", "FillFraction"]}}],
        table["Checks", {{"revalidation", get["PoincareOrbitRevalidation", "Verdict"]}, {"rotation shift", get["PoincareOrbitRevalidation", "RotationShift"]}, {"periodic orbits", With[{l = get["PoincarePeriodicOrbits", "Orbits"]}, If[ListQ[l], Length[l], l]]}}]}}, Alignment -> {Left, Top}, Spacings -> {3, 0}],
     If[ListQ[get["PoincarePeriodicOrbits", "Orbits"]] && get["PoincarePeriodicOrbits", "Orbits"] =!= {},
       Column[{txt["Periodic orbits", 11, Bold, $accent], Grid[Prepend[Map[txt[#, 10, $ink] & /@ {#["Period"], Row[Map[number[#, 7] &, First[#["Points"]]], ", "], number[#["Time"]], number[#["Trace"]], #["Classification"]} &, get["PoincarePeriodicOrbits", "Orbits"]], txt[#, 10, $muted] & /@ {"period", "point", "time", "trace", "class"}], Alignment -> Left, Spacings -> {2, 0.6}]}], Nothing],
     If[AssociationQ[get["PoincareChaosIndicators", "MEGNO"]], Row[{chaosPanel[r["PoincareChaosIndicators"], "MEGNO", {ImageSize -> 0.46 w}], Spacer[8], chaosPanel[r["PoincareChaosIndicators"], "SALI", {ImageSize -> 0.46 w}]}], Nothing]},
    Spacings -> 1.4], Background -> White, FrameStyle -> GrayLevel[0.85], RoundingRadius -> 6, FrameMargins -> 16]];

End[];
EndPackage[];

(* ::Package:: *)
(* Indicators: maximal Lyapunov exponent, MEGNO, SALI and GALI from one integration of the variational equations.
   Benettin et al., Meccanica 15 (1980) 9; Cincotta and Simo, Astron. Astrophys. Suppl. 147 (2000) 205;
   Skokos, J. Phys. A 34 (2001) 10029; Skokos, Bountis and Antonopoulos, Physica D 231 (2007) 30. *)

BeginPackage["EChanLopez`PoincareSectionTools`Chaos`Indicators`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`",
   "EChanLopez`PoincareSectionTools`Core`Integration`", "EChanLopez`PoincareSectionTools`Core`OrbitData`"}];

{indicators};

Begin["`Private`"];

$integration = {"IndicatorTime" -> Automatic, "IndicatorPrecisionGoal" -> 10, "IntegrationMethod" -> Automatic, MaxStepSize -> Automatic, WorkingPrecision -> Automatic};
$thresholds = <|"MEGNO" -> {2.3, 3}, "SALI" -> {10^-8, 10^-4}|>;
Options[PoincareChaosIndicators] = Append[$integration, "ClassificationThresholds" -> Automatic];
Scan[(Options[#] = $integration) &, {PoincareLyapunovExponent, PoincareMEGNO, PoincareSALI, PoincareGALI}];
Scan[defineObjectMessages, {PoincareChaosIndicators, PoincareLyapunovExponent, PoincareMEGNO, PoincareSALI, PoincareGALI}];
defineMessages[PoincareChaosIndicators, {"ind" -> "The indicators `1` must be a list with elements among `2`."}];
defineMessages[PoincareGALI, {"order" -> "The order `1` must be 2, 3 or 4."}];

$names = {"LyapunovExponent", "MEGNO", "SALI", "GALI"};
(* four orthonormal deviation vectors in general position, fixed so that the results are reproducible *)
$basis = {{1, 31/100, -72/100, 24/100}, {-43/100, 1, 18/100, -65/100}, {27/100, -58/100, 1, 36/100}, {61/100, 14/100, -29/100, 1}};

options[head_, opts_] := Module[{o}, checkOptions[head, opts]; o = optionValues[head, opts];
  require[o["IndicatorTime"] === Automatic || (realQ[o["IndicatorTime"]] && o["IndicatorTime"] > 0), "IndicatorTime", o["IndicatorTime"]];
  require[realQ[o["IndicatorPrecisionGoal"]] && o["IndicatorPrecisionGoal"] >= 2, "IndicatorPrecisionGoal", o["IndicatorPrecisionGoal"]];
  If[KeyExistsQ[o, "ClassificationThresholds"], With[{t = Replace[o["ClassificationThresholds"], {Automatic -> $thresholds, x : (_Association | {___Rule}) :> Join[$thresholds, Association[x]], _ -> <||>}]},
      require[Keys[t] === Keys[$thresholds] && AllTrue[Values[t], realVectorQ[#, 2] && #[[1]] <= #[[2]] &], "ClassificationThresholds", o["ClassificationThresholds"]]; o["ClassificationThresholds"] = t]];
  o];

PoincareChaosIndicators[sys_?systemQ, orbit_, opts : OptionsPattern[]] := forOrbits[PoincareChaosIndicators, sys, orbit, all[$names, {opts}]];
PoincareChaosIndicators[sys_?systemQ, orbit_, names : {___String}, opts : OptionsPattern[]] := forOrbits[PoincareChaosIndicators, sys, orbit, all[names, {opts}]];
PoincareChaosIndicators[orbit_, opts : OptionsPattern[]] := forOrbits[PoincareChaosIndicators, None, orbit, all[$names, {opts}]];
PoincareChaosIndicators[orbit_, names : {___String}, opts : OptionsPattern[]] := forOrbits[PoincareChaosIndicators, None, orbit, all[names, {opts}]];
all[names_, opts_][orbit_] := Module[{o = options[PoincareChaosIndicators, opts], r},
  If[names === {} || ! SubsetQ[$names, names], fail["ind", {names, $names}]];
  r = indicators[orbit, o];
  KeyDrop[r, Complement[$names, names]]];

indicators[orbit_, o_] := Module[{sys = orbit["System"], T, s, ts, run, svd, lyap, megno, mean, sali, gali, err, blank},
  T = N[If[o["IndicatorTime"] === Automatic, Max[orbit["RequestedTime"], 100], o["IndicatorTime"]]];
  s = inheritedSettings[lastSettings[orbit], o, o["IndicatorPrecisionGoal"]];
  ts = Subdivide[T/400, T, 399];
  run = integrateDeviations[sys, orbit["InitialState"], T, Orthogonalize[N[$basis, 40]], ts, s];
  If[run["Status"] =!= "Completed", blank = Missing["IntegrationFailure"];
    Return[<|"Type" -> "PoincareChaosIndicators", "Status" -> "IntegrationFailure", "Reliability" -> "Undetermined", "Classification" -> blank, "Time" -> T, "LyapunovExponent" -> blank, "MEGNO" -> blank, "SALI" -> blank, "GALI" -> blank, "EnergyError" -> blank, "Provenance" -> provenance[orbit, o]|>]];
  run = Map[If[ListQ[#] && ArrayQ[#, _, NumberQ], N[#], #] &, run];
  lyap = Max[run["Growth"][[-1]]]/T;
  megno = 2 run["W"]/ts; mean = run["Z"]/ts;
  svd = Map[Function[U, Module[{V = Map[Normalize, U]}, {Min[Norm[V[[1]] + V[[2]]], Norm[V[[1]] - V[[2]]]], Table[With[{x = SingularValueList[Take[V, k], Tolerance -> 0]}, If[Length[x] < k, 0., Times @@ x]], {k, 2, 4}]}]], run["Vectors"]];
  sali = svd[[All, 1]]; gali = svd[[All, 2]];
  err = energyError[sys, run["States"]];
  <|"Type" -> "PoincareChaosIndicators", "Status" -> "Computed", "Reliability" -> "Estimated", "Classification" -> classify[Last[mean], Last[sali], Lookup[o, "ClassificationThresholds", $thresholds]], "Time" -> T,
    "LyapunovExponent" -> <|"Value" -> lyap, "FiniteTime" -> Transpose[{ts, run["Growth"][[All, 1]]/ts}], "Local" -> Transpose[{Most[ts] + Differences[ts]/2, Differences[run["Growth"][[All, 1]]]/Differences[ts]}]|>,
    "MEGNO" -> <|"Value" -> Last[mean], "Series" -> Transpose[{ts, megno}], "MeanSeries" -> Transpose[{ts, mean}]|>,
    "SALI" -> <|"Value" -> Last[sali], "Series" -> Transpose[{ts, sali}]|>,
    "GALI" -> AssociationThread[{2, 3, 4}, Table[<|"Value" -> gali[[-1, k]], "Series" -> Transpose[{ts, gali[[All, k]]}]|>, {k, 3}]],
    "EnergyError" -> err, "Provenance" -> provenance[orbit, o]|>];

(* chaotic if one indicator is beyond its chaotic threshold; regular only if both are on the regular side *)
classify[m_, s_, t_] := Which[m > t["MEGNO"][[2]] || s < t["SALI"][[1]], "Chaotic", m <= t["MEGNO"][[1]] && s > t["SALI"][[2]], "Regular", True, "Undetermined"];

(* ---- one indicator ----
   With the result of PoincareChaosIndicators nothing is integrated. *)
single[head_, name_, part_][r_] := Module[{x = Lookup[r, name, Missing["NotAvailable"]]},
  If[AssociationQ[x] && part =!= None, x = x[part]];
  Join[<|"Type" -> SymbolName[head], "Status" -> If[AssociationQ[x], "Computed", If[r["Status"] === "Computed", "NotAvailable", r["Status"]]], "Reliability" -> r["Reliability"], "Time" -> r["Time"]|>,
    If[AssociationQ[x], x, <|"Value" -> Missing["NotAvailable"]|>], <|"Provenance" -> r["Provenance"]|>]];
resultQ[r_] := AssociationQ[r] && Lookup[r, "Type"] === "PoincareChaosIndicators";

MapThread[Function[{head, name},
   head[r_?resultQ] := single[head, name, None][r];
   head[l : {__?resultQ}] := Map[head, l];
   head[sys_?systemQ, orbit_, opts : OptionsPattern[]] := forOrbits[head, sys, orbit, single[head, name, None][indicators[#, options[head, {opts}]]] &];
   head[orbit_, opts : OptionsPattern[]] := forOrbits[head, None, orbit, single[head, name, None][indicators[#, options[head, {opts}]]] &]],
  {{PoincareLyapunovExponent, PoincareMEGNO, PoincareSALI}, {"LyapunovExponent", "MEGNO", "SALI"}}];
order[k_] := If[! MemberQ[{2, 3, 4}, k], fail["order", {k}]];
PoincareGALI[r_?resultQ, k_] := catchFor[PoincareGALI, order[k]; single[PoincareGALI, "GALI", k][r]];
PoincareGALI[l : {__?resultQ}, k_] := Map[PoincareGALI[#, k] &, l];
PoincareGALI[sys_?systemQ, orbit_, k_, opts : OptionsPattern[]] := forOrbits[PoincareGALI, sys, orbit, (order[k]; single[PoincareGALI, "GALI", k][indicators[#, options[PoincareGALI, {opts}]]]) &];
PoincareGALI[orbit_, k_, opts : OptionsPattern[]] := forOrbits[PoincareGALI, None, orbit, (order[k]; single[PoincareGALI, "GALI", k][indicators[#, options[PoincareGALI, {opts}]]]) &];

End[];
EndPackage[];

(* ::Package:: *)
(* Integration: the only place of the core that solves the equations of motion. The solution is not kept: the
   crossings, the final state and the arc length are recorded while NDSolve runs. *)

BeginPackage["EChanLopez`PoincareSectionTools`Core`Integration`",
  {"EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`"}];

{integrate, $integrationOptions, integrationSettings, checkIntegration, ndsolveOptions, $integrationCount, energyError, defineIntegrationMessages};

Begin["`Private`"];

$integrationCount = 0;

$integrationOptions = {"IntegrationMethod" -> Automatic, MaxStepSize -> 0.1, AccuracyGoal -> 12, PrecisionGoal -> 12,
   WorkingPrecision -> MachinePrecision, "EscapeRadius" -> Infinity, "EnergyErrorTolerance" -> 10^-6};
$defaultMethod = {"ExplicitRungeKutta", "DifferenceOrder" -> 8};

SetAttributes[defineIntegrationMessages, HoldFirst];
defineIntegrationMessages[head_] := defineMessages[head, {
  "tmax" -> "The integration time `1` must be a positive real number.",
  "intopt" -> "The value `2` of the option `1` is not valid.",
  "IntegrationFailure" -> "The integration stopped at time `1`, before the requested time `2`: `3`.",
  "energy" -> "The energy error `1` is larger than the tolerance `2`."}];

checkIntegration[o_] := (
  If[! MatchQ[o[MaxStepSize], Automatic | Infinity] && ! (realQ[o[MaxStepSize]] && o[MaxStepSize] > 0), fail["intopt", {MaxStepSize, o[MaxStepSize]}]];
  Scan[If[! (o[#] === Automatic || o[#] === Infinity || realQ[o[#]]), fail["intopt", {#, o[#]}]] &, {AccuracyGoal, PrecisionGoal}];
  If[! (o[WorkingPrecision] === MachinePrecision || (realQ[o[WorkingPrecision]] && o[WorkingPrecision] >= 10)), fail["intopt", {WorkingPrecision, o[WorkingPrecision]}]];
  If[! (o["EscapeRadius"] === Infinity || (realQ[o["EscapeRadius"]] && o["EscapeRadius"] > 0)), fail["intopt", {"EscapeRadius", o["EscapeRadius"]}]];
  If[! (realQ[o["EnergyErrorTolerance"]] && o["EnergyErrorTolerance"] > 0), fail["intopt", {"EnergyErrorTolerance", o["EnergyErrorTolerance"]}]]);

integrationSettings[o_] := KeyTake[o, Keys[$integrationOptions]];
ndsolveOptions[o_] := {Method -> Replace[o["IntegrationMethod"], Automatic -> $defaultMethod], MaxSteps -> Infinity,
   MaxStepSize -> o[MaxStepSize], AccuracyGoal -> o[AccuracyGoal], PrecisionGoal -> o[PrecisionGoal], WorkingPrecision -> o[WorkingPrecision]};

(* orbit from the state s0 at time t0 to time t1 *)
integrate[sys_, s0_, {t0_, t1_}, o_] := Module[
  {t, x, len, X, F, rate, eqs, run, crossings, last, stop = None, steps = 0, index = sys["Section"]["Index"], value = sys["Section"]["Value"],
   radius = o["EscapeRadius"], ta, tb, start, tol, rt = runtime[sys]},
  $integrationCount++;
  {ta, tb, start} = If[o[WorkingPrecision] === MachinePrecision, N[{t0, t1, s0}], SetPrecision[{t0, t1, s0}, o[WorkingPrecision]]];
  X = Table[x[i][t], {i, 4}];
  F = sys["VectorField"] /. Thread[zs -> X];
  rate = F[[index]];
  last = {ta, start, 0};
  eqs = Join[Thread[D[X, t] == F], {len'[t] == Sqrt[Total[F^2]]}, Thread[(X /. t -> ta) == start], {len[ta] == 0},
    {With[{y = X, g = X[[index]] - value, r = rate}, WhenEvent[g == 0, Sow[{t, y, r}, $crossing]]]},
    If[radius === Infinity, {}, {With[{y = X, r = radius, s = len[t]}, WhenEvent[Max[Abs[y]] > r, stop = {t, y, s}; "StopIntegration"]]}]];
  (* the messages of NDSolve are kept with the result instead of being hidden *)
  run = With[{e = eqs, y = X, s = len[t], op = Sequence @@ ndsolveOptions[o]},
    EvaluationData[Reap[NDSolve[e, {}, {t, ta, tb}, op, StepMonitor :> (steps++; last = {t, y, s})], $crossing]]];
  If[stop =!= None, last = stop];
  If[! VectorQ[Flatten[last], NumberQ], last = {ta, start, 0}];
  crossings = If[MatchQ[run["Result"], {_, {__}}], run["Result"][[2, 1]], {}];
  tol = 10^-9;
  crossings = Select[SortBy[crossings, First], #[[1]] > ta + tol && #[[1]] <= last[[1]] + tol &];
  crossings = Map[First, Split[crossings, #2[[1]] - #1[[1]] < tol &]];
  <|"Status" -> Which[stop =!= None, "Escaped", last[[1]] >= tb - 10^-8 (1 + Abs[tb]), "Completed", True, "IntegrationFailure"],
    "Times" -> column[crossings, 1], "States" -> column[crossings, 2], "SectionRates" -> column[crossings, 3],
    "FinalTime" -> last[[1]], "FinalState" -> pack[last[[2]]], "ArcLength" -> last[[3]], "Steps" -> steps,
    "Messages" -> DeleteDuplicates[Map[ToString, Lookup[run, "Messages", {}]]]|>];

column[{}, _] := {};
column[l_, k_] := pack[l[[All, k]]];
pack[l_] := If[MachineNumberQ[First[Flatten[l]]], Developer`ToPackedArray[N[l]], l];

(* largest difference between the energy and H on the given states *)
energyError[sys_, states_] := With[{H = runtime[sys]["Hamiltonian"], e = sys["Energy"]}, N[Max[Abs[Map[(H @@ #) - e &, states]]]]];

End[];
EndPackage[];

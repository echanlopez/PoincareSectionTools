(* ::Package:: *)
(* Integration: the only place of the core that solves the equations of motion. The solution is not kept: the
   crossings, the final state and the arc length are recorded while NDSolve runs. *)

BeginPackage["EChanLopez`PoincareSectionTools`Core`Integration`",
  {"EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`"}];

{integrate, integrateVariational, integrateDeviations, integrateSymplectic, inheritedSettings, $integrationOptions, integrationSettings, checkIntegration, ndsolveOptions, $integrationCount, energyError, defineIntegrationMessages};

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
  {t, x, len, X, F, rate, eqs, run, crossings, last, stop = None, steps = 0, index = sys["Section"]["Index"],
   radius = o["EscapeRadius"], ta, tb, start},
  $integrationCount++;
  {ta, tb, start} = If[o[WorkingPrecision] === MachinePrecision, N[{t0, t1, s0}], SetPrecision[{t0, t1, s0}, o[WorkingPrecision]]];
  X = Table[x[i][t], {i, 4}];
  F = sys["VectorField"] /. Thread[zs -> X];
  rate = F[[index]];
  last = {ta, start, 0};
  eqs = Join[Thread[D[X, t] == F], {len'[t] == Sqrt[Total[F^2]]}, Thread[(X /. t -> ta) == start], {len[ta] == 0},
    {With[{y = X, g = sys["Section"]["Event"] /. Thread[zs -> X], r = rate}, WhenEvent[g == 0, Sow[{t, y, r}, $crossing]]]},
    If[radius === Infinity, {}, {With[{y = X, r = radius, s = len[t]}, WhenEvent[Max[Abs[y]] > r, stop = {t, y, s}; "StopIntegration"]]}]];
  (* the messages of NDSolve are kept with the result instead of being hidden *)
  run = With[{e = eqs, y = X, s = len[t], op = Sequence @@ ndsolveOptions[o]},
    EvaluationData[Reap[NDSolve[e, {}, {t, ta, tb}, op, StepMonitor :> (steps++; last = {t, y, s})], $crossing]]];
  If[stop =!= None, last = stop];
  If[! VectorQ[Flatten[last], NumberQ], last = {ta, start, 0}];
  crossings = sown[run, ta, last[[1]]];
  <|"Status" -> Which[stop =!= None, "Escaped", last[[1]] >= tb - 10^-8 (1 + Abs[tb]), "Completed", True, "IntegrationFailure"],
    "Times" -> column[crossings, 1], "States" -> column[crossings, 2], "SectionRates" -> column[crossings, 3],
    "FinalTime" -> last[[1]], "FinalState" -> pack[last[[2]]], "ArcLength" -> last[[3]], "Steps" -> steps,
    "Messages" -> messages[run]|>];

(* crossings after the initial time, in order and without repetitions *)
sown[run_, ta_, tb_] := With[{c = If[MatchQ[run["Result"], {_, {__}}], run["Result"][[2, 1]], {}], tol = 10^-9},
   Map[First, Split[Select[SortBy[c, First], #[[1]] > ta + tol && #[[1]] <= tb + tol &], #2[[1]] - #1[[1]] < tol &]]];
messages[run_] := DeleteDuplicates[Map[ToString, Lookup[run, "Messages", {}]]];

column[{}, _] := {};
column[l_, k_] := pack[l[[All, k]]];
pack[l_] := If[MachineNumberQ[First[Flatten[l]]], Developer`ToPackedArray[N[l]], l];

(* settings of an analysis: those of the orbit, except the ones that the caller gives, and one goal for both errors *)
inheritedSettings[base_, o_, goal_] := Module[{s = Join[Association[$integrationOptions], If[AssociationQ[base], base, <||>]]},
  Scan[If[KeyExistsQ[o, #] && o[#] =!= Automatic, s[#] = o[#]] &, {"IntegrationMethod", MaxStepSize, WorkingPrecision}];
  s = Join[s, <|AccuracyGoal -> goal, PrecisionGoal -> goal|>];
  checkIntegration[s];
  s];

(* the flow and its Jacobian matrix M, with M(0) = 1 and M' = DX M, recorded at the crossings of the section *)
integrateVariational[sys_, s0_, tmax_, o_] := Module[{t, x, m, X, M, F, DF, eqs, run, last = 0, start, tb, c},
  $integrationCount++;
  {start, tb} = If[o[WorkingPrecision] === MachinePrecision, N[{s0, tmax}], SetPrecision[{s0, tmax}, o[WorkingPrecision]]];
  X = Table[x[i][t], {i, 4}]; M = Table[m[i, j][t], {i, 4}, {j, 4}];
  F = sys["VectorField"] /. Thread[zs -> X]; DF = fieldJacobian[sys] /. Thread[zs -> X];
  eqs = Join[Thread[D[X, t] == F], Thread[Flatten[D[M, t]] == Flatten[DF . M]], Thread[(X /. t -> 0) == start], Thread[Flatten[M /. t -> 0] == Flatten[IdentityMatrix[4]]],
    {With[{y = X, n = M, g = sys["Section"]["Event"] /. Thread[zs -> X]}, WhenEvent[g == 0, Sow[{t, y, n}, $crossing]]]}];
  (* a step of Newton's method can start an orbit that escapes; its status tells it, so this one message is not shown *)
  run = Quiet[With[{e = eqs, op = Sequence @@ ndsolveOptions[o]}, EvaluationData[Reap[NDSolve[e, {}, {t, 0, tb}, op, StepMonitor :> (last = t)], $crossing]]], NDSolve::ndsz];
  c = sown[run, 0, last];
  <|"Status" -> If[last >= tb (1 - 10^-8), "Completed", "IntegrationFailure"], "FinalTime" -> last, "Times" -> c[[All, 1]], "States" -> c[[All, 2]], "Jacobians" -> c[[All, 3]], "Messages" -> messages[run]|>];

(* Four deviation vectors of unit length, u' = A u - (u.A.u) u with A = DX, and the logarithms of their growth,
   l' = u.A.u. This is the continuous form of the renormalization of Benettin et al. (1980). The integrals
   w = Integral[s l1'(s)] and Integral[2 w/s] give MEGNO and its mean. Values at the times ts.
   The stiffness test of the default method is off because the normalization term sets it off on chaotic orbits, where
   the equations are not stiff. The dense output of the method is used: with the usual cubic interpolation the values
   between steps would be several orders of magnitude less accurate than the steps. *)
$deviationMethod = Append[$defaultMethod, "StiffnessTest" -> False];
integrateDeviations[sys_, s0_, tmax_, basis_, ts_, o_] := Module[{t, x, u, l, w, z, X, U, L, F, DF, quad, eqs, run, sol, vars, start, tb, b},
  $integrationCount++;
  {start, tb, b} = If[o[WorkingPrecision] === MachinePrecision, N[{s0, tmax, basis}], SetPrecision[{s0, tmax, basis}, o[WorkingPrecision]]];
  X = Table[x[i][t], {i, 4}]; U = Table[u[i, j][t], {i, 4}, {j, 4}]; L = Table[l[i][t], {i, 4}];
  F = sys["VectorField"] /. Thread[zs -> X]; DF = fieldJacobian[sys] /. Thread[zs -> X];
  quad = Map[# . DF . # &, U];
  eqs = Join[Thread[D[X, t] == F], Flatten[Table[Thread[D[U[[i]], t] == DF . U[[i]] - quad[[i]] U[[i]]], {i, 4}]], Thread[D[L, t] == quad],
    {w'[t] == t quad[[1]], z'[t] == 2 w[t]/(t + 10^-12)}, Thread[(X /. t -> 0) == start], Thread[Flatten[U /. t -> 0] == Flatten[b]], Thread[(L /. t -> 0) == 0], {w[0] == 0, z[0] == 0}];
  vars = Join[Array[x, 4], Flatten[Array[u, {4, 4}]], Array[l, 4], {w, z}];
  run = With[{e = eqs, v = vars, op = Sequence @@ ndsolveOptions[Append[o, "IntegrationMethod" -> Replace[o["IntegrationMethod"], Automatic -> $deviationMethod]]]},
    EvaluationData[NDSolve[e, v, {t, 0, tb}, op, InterpolationOrder -> All]]];
  sol = run["Result"];
  If[! MatchQ[sol, {{__Rule}}] || (x[1] /. First[sol])["Domain"][[1, 2]] < tb (1 - 10^-8), Return[<|"Status" -> "IntegrationFailure", "Messages" -> messages[run]|>]];
  sol = Transpose[Map[(# /. First[sol])[ts] &, vars]];
  <|"Status" -> "Completed", "States" -> sol[[All, 1 ;; 4]], "Vectors" -> Map[Partition[#, 4] &, sol[[All, 5 ;; 20]]], "Growth" -> sol[[All, 21 ;; 24]], "W" -> sol[[All, 25]], "Z" -> sol[[All, 26]], "Messages" -> messages[run]|>];

(* fixed-step symplectic method of order 6 for H = T(p) + V(q); the arc length is not part of the Hamiltonian system *)
integrateSymplectic[sys_, s0_, tmax_, h_] := Module[{t, x, X, F, rate, eqs, run, last = {0, s0}, steps = 0, index = sys["Section"]["Index"], c},
  $integrationCount++;
  X = Table[x[i][t], {i, 4}]; F = sys["VectorField"] /. Thread[zs -> X]; rate = F[[index]];
  eqs = Join[Thread[D[X, t] == F], Thread[(X /. t -> 0) == N[s0]], {With[{y = X, g = sys["Section"]["Event"] /. Thread[zs -> X], r = rate}, WhenEvent[g == 0, Sow[{t, y, r}, $crossing]]]}];
  run = With[{e = eqs, y = X, q = Map[x, sys["CanonicalPairs"][[All, 1]]]},
    EvaluationData[Reap[NDSolve[e, {}, {t, 0, N[tmax]}, Method -> {"SymplecticPartitionedRungeKutta", "DifferenceOrder" -> 6, "PositionVariables" -> q},
        StartingStepSize -> h, MaxSteps -> Infinity, StepMonitor :> (steps++; last = {t, y})], $crossing]]];
  c = sown[run, 0, last[[1]]];
  <|"Status" -> If[last[[1]] >= tmax (1 - 10^-8), "Completed", "IntegrationFailure"], "Times" -> column[c, 1], "States" -> column[c, 2], "SectionRates" -> column[c, 3],
    "FinalTime" -> last[[1]], "FinalState" -> pack[last[[2]]], "ArcLength" -> Missing["NotComputed"], "Steps" -> steps, "Messages" -> messages[run]|>];

(* largest difference between the energy and H on the given states *)
energyError[sys_, states_] := With[{H = runtime[sys]["Hamiltonian"], e = sys["Energy"]}, N[Max[Abs[Map[(H @@ #) - e &, states]]]]];

End[];
EndPackage[];

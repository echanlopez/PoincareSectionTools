(* ::Package:: *)
(* Revalidation: the same initial state integrated again, with stricter goals or with a symplectic method, and compared
   with the orbit. D2: the comparison covers the whole orbit, also after an extension. *)

BeginPackage["EChanLopez`PoincareSectionTools`Analysis`Revalidation`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`",
   "EChanLopez`PoincareSectionTools`Core`Integration`", "EChanLopez`PoincareSectionTools`Core`OrbitData`", "EChanLopez`PoincareSectionTools`Analysis`Recurrence`"}];

Begin["`Private`"];

Options[PoincareOrbitRevalidation] = {"RevalidationMode" -> "ToleranceRefinement", "RevalidationDigits" -> 4, "RotationTolerance" -> 10^-3, "SymplecticStepSize" -> 0.01};
defineObjectMessages[PoincareOrbitRevalidation]; defineIntegrationMessages[PoincareOrbitRevalidation];

PoincareOrbitRevalidation[sys_?systemQ, orbit_, opts : OptionsPattern[]] := forOrbits[PoincareOrbitRevalidation, sys, orbit, revalidate[{opts}]];
PoincareOrbitRevalidation[orbit_, opts : OptionsPattern[]] := forOrbits[PoincareOrbitRevalidation, None, orbit, revalidate[{opts}]];

(* H = T(p) + V(q): the mixed derivatives vanish identically *)
separableQ[sys_] := With[{c = sys["CanonicalPairs"], h = sys["Hamiltonian"]}, ListQ[c] && AllTrue[Tuples[{c[[All, 1]], c[[All, 2]]}], TrueQ[Simplify[D[h, zs[[#[[1]]]], zs[[#[[2]]]]]] === 0] &]];
circular[a_, b_] := If[NumericQ[a] && NumericQ[b], With[{d = Mod[a - b, 1]}, Min[d, 1 - d]], Missing["NotAvailable"]];

revalidate[opts_][orbit_] := Module[{o, sys = orbit["System"], T = orbit["RequestedTime"], s, run, new, w, shift, p, q, n, size, out},
  checkOptions[PoincareOrbitRevalidation, opts]; o = optionValues[PoincareOrbitRevalidation, opts];
  require[MemberQ[{"ToleranceRefinement", "Symplectic"}, o["RevalidationMode"]], "RevalidationMode", o["RevalidationMode"]];
  require[IntegerQ[o["RevalidationDigits"]] && 1 <= o["RevalidationDigits"] <= 8, "RevalidationDigits", o["RevalidationDigits"]];
  Scan[require[realQ[o[#]] && o[#] > 0, #, o[#]] &, {"RotationTolerance", "SymplecticStepSize"}];
  out[status_, a_] := Join[<|"Type" -> "PoincareOrbitRevalidation", "Status" -> status, "Reliability" -> If[status === "Computed", "NumericallyValidated", "Undetermined"], "Verdict" -> "Inconclusive", "Mode" -> o["RevalidationMode"]|>,
     AssociationMap[Missing[status] &, {"Settings", "RotationNumbers", "RotationShift", "EnergyErrors", "ReturnsCompared", "ReturnsStayingClose", "Orbit"}], a, <|"Provenance" -> provenance[orbit, o]|>];
  If[orbit["Status"] =!= "Completed", Return[out["OrbitNotCompleted", <||>]]];
  s = lastSettings[orbit];
  If[o["RevalidationMode"] === "Symplectic",
    If[! separableQ[sys], Return[out["NotSeparable", <||>]]];
    s = Join[s, <|"IntegrationMethod" -> {"SymplecticPartitionedRungeKutta", "DifferenceOrder" -> 6}, MaxStepSize -> o["SymplecticStepSize"], "EnergyErrorTolerance" -> orbit["EnergyErrorTolerance"]|>];
    run = integrateSymplectic[sys, orbit["InitialState"], T, o["SymplecticStepSize"]],
    s = stricter[s, o["RevalidationDigits"]];
    run = integrate[sys, orbit["InitialState"], {0, T}, s]];
  If[run["Status"] =!= "Completed", Return[out[run["Status"], <|"Settings" -> s|>]]];
  new = recomputedOrbit[PoincareOrbitRevalidation, orbit, run, s];
  p = orbit["ReturnMapPoints"]; q = new["ReturnMapPoints"];
  w = Map[rotation[#, Mean[N[#]]]["RotationNumber"] &, {p, q}]; shift = circular @@ w;
  n = Min[Length[p], Length[q]];
  size = Max[Map[Max[#] - Min[#] &, Transpose[N[p]]]];
  out["Computed", <|"Verdict" -> Which[! NumericQ[shift], "Inconclusive", shift > o["RotationTolerance"], "ToleranceSensitive", True, "Stable"], "Settings" -> s, "RotationNumbers" -> w, "RotationShift" -> shift,
     "EnergyErrors" -> {orbit["EnergyError"], new["EnergyError"]}, "ReturnsCompared" -> n, "ReturnsStayingClose" -> LengthWhile[Range[n], Norm[wrap[sys, p[[#]] - q[[#]]]] <= 0.01 size &], "Orbit" -> new|>]];

(* more digits, half the maximal step, and a higher working precision for goals above 13: with machine numbers the
   crossings can no longer be located to that accuracy *)
stricter[s_, digits_] := Module[{a, p, m = s[MaxStepSize]},
  {a, p} = Map[If[realQ[s[#]], s[#], 8] + digits &, {AccuracyGoal, PrecisionGoal}];
  Join[s, <|AccuracyGoal -> a, PrecisionGoal -> p, MaxStepSize -> If[realQ[m], m, 0.1]/2, WorkingPrecision -> If[Max[a, p] > 13, Max[Replace[s[WorkingPrecision], MachinePrecision -> 24], Max[a, p] + 8], s[WorkingPrecision]]|>]];

End[];
EndPackage[];

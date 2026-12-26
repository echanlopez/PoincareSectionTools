(* ::Package:: *)
(* Candidates: close returns |z(j+k) - z(j)| among the stored points of the return map. Nothing is integrated. *)

BeginPackage["EChanLopez`PoincareSectionTools`PeriodicOrbits`Candidates`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`",
   "EChanLopez`PoincareSectionTools`Core`OrbitData`", "EChanLopez`PoincareSectionTools`Geometry`AdmissibleRegion`"}];

{candidates, $candidateOptions, checkCandidateOptions};

Begin["`Private`"];

$candidateOptions = {"MaxPeriod" -> 4, "CandidateTolerance" -> 0.02, "ProjectionRange" -> Automatic};
Options[PoincarePeriodicOrbitCandidates] = $candidateOptions;
defineObjectMessages[PoincarePeriodicOrbitCandidates];

checkCandidateOptions[o_] := (
  require[IntegerQ[o["MaxPeriod"]] && o["MaxPeriod"] >= 1, "MaxPeriod", o["MaxPeriod"]];
  require[realQ[o["CandidateTolerance"]] && o["CandidateTolerance"] > 0, "CandidateTolerance", o["CandidateTolerance"]]);

PoincarePeriodicOrbitCandidates[sys_?systemQ, orbit_, opts : OptionsPattern[]] := forOrbits[PoincarePeriodicOrbitCandidates, sys, orbit, find[{opts}]];
PoincarePeriodicOrbitCandidates[orbit_, opts : OptionsPattern[]] := forOrbits[PoincarePeriodicOrbitCandidates, None, orbit, find[{opts}]];
find[opts_][orbit_] := Module[{o}, checkOptions[PoincarePeriodicOrbitCandidates, opts]; o = optionValues[PoincarePeriodicOrbitCandidates, opts]; checkCandidateOptions[o]; candidates[orbit, o]];

(* the tolerance is relative to the projection range; a period is omitted when one of its divisors gave a candidate *)
candidates[orbit_, o_] := Module[{sys = orbit["System"], range, scale, p, st, tt, found = {}, d, j},
  range = projectionRange[sys, o["ProjectionRange"]];
  scale = Max[range[[All, 2]] - range[[All, 1]]];
  {p, st, tt} = Values[orbit[{"ReturnMapPoints", "ReturnMapStates", "ReturnMapTimes"}]];
  Do[If[Length[p] > k && ! AnyTrue[found, Divisible[k, #["Period"]] &],
      d = Sqrt[Total[wrap[sys, Drop[p, k] - Drop[p, -k]]^2, {2}]]; j = First[Ordering[d, 1]];
      If[d[[j]] <= o["CandidateTolerance"] scale,
        AppendTo[found, <|"Period" -> k, "Point" -> p[[j]], "LiftValue" -> st[[j, sys["LiftIndex"]]], "ReturnTime" -> tt[[j + k]] - tt[[j]], "Orientation" -> Sign[orbit["InitialSectionRate"]],
           "Distance" -> d[[j]], "RelativeDistance" -> d[[j]]/scale, "Index" -> j|>]]], {k, o["MaxPeriod"]}];
  <|"Type" -> "PoincarePeriodicOrbitCandidates", "Status" -> If[found === {}, "NoneFound", "Found"], "Reliability" -> "Estimated", "Candidates" -> found, "Scale" -> scale,
    "System" -> sys, "Settings" -> lastSettings[orbit], "Provenance" -> provenance[orbit, o]|>];

End[];
EndPackage[];

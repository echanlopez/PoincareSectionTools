(* ::Package:: *)
(* Continuation: a periodic orbit followed in the energy. Each energy starts from the orbit of the previous one, and the
   energies where the trace crosses 2, -2, -1 and 0 are refined with verified orbits. *)

BeginPackage["EChanLopez`PoincareSectionTools`Analysis`Continuation`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`",
   "EChanLopez`PoincareSectionTools`Core`OrbitData`", "EChanLopez`PoincareSectionTools`PeriodicOrbits`Stability`", "EChanLopez`PoincareSectionTools`PeriodicOrbits`Monodromy`"}];

Begin["`Private`"];

Options[PoincareEnergyContinuation] = $refinementOptions;
defineObjectMessages[PoincareEnergyContinuation];
defineMessages[PoincareEnergyContinuation, {"porbit" -> "`1` is not a verified periodic orbit.", "energies" -> "The energies `1` must be a list of real numbers with at least one value different from the energy of the orbit.",
   "zero" -> "The energy of the orbit is zero, so the energies cannot be chosen automatically."}];

PoincareEnergyContinuation[p_, opts : OptionsPattern[]] := PoincareEnergyContinuation[p, Automatic, opts];
PoincareEnergyContinuation[p_, energies : (_List | Automatic), opts : OptionsPattern[]] := catchFor[PoincareEnergyContinuation, Module[{o, e0, es, up, down, branch, tr, points},
   If[! periodicOrbitQ[p], fail["porbit", {Short[p]}]];
   checkOptions[PoincareEnergyContinuation, {opts}];
   (* the options of the orbit are kept, except those given now *)
   o = refinementSettings[Join[KeyDrop[p["Options"], "Settings"], Association[Flatten[{opts}]]], p["Options"]["Settings"]];
   e0 = p["System"]["Energy"];
   es = If[energies === Automatic, If[TrueQ[e0 == 0], fail["zero"], N[e0] Subdivide[0.8, 1.2, 24]], energies];
   If[! VectorQ[es, realQ] || Select[es, # != e0 &] === {}, fail["energies", {energies}]];
   es = DeleteDuplicates[Sort[Select[es, # != e0 &]], Equal];
   up = follow[p, Select[es, # > e0 &], o]; down = follow[p, Reverse[Select[es, # < e0 &]], o];
   branch = Join[Reverse[down], {p}, up]; tr = Lookup[branch, "Trace"];
   points = Flatten[Table[If[(tr[[i]] - c[[1]]) (tr[[i + 1]] - c[[1]]) < 0, critical[branch[[i]], branch[[i + 1]], c, o], Nothing], {i, Length[branch] - 1}, {c, $critical}], 1];
   <|"Type" -> "PoincareEnergyContinuation", "Status" -> If[Length[branch] == Length[es] + 1, "Completed", "Interrupted"], "Reliability" -> "NumericallyValidated", "Period" -> p["Period"], "Energies" -> Map[energy, branch], "Traces" -> tr,
     "Points" -> Map[First[#["Points"]] &, branch], "Times" -> Lookup[branch, "Time"], "Classifications" -> Lookup[branch, "Classification"], "Orbits" -> branch, "CriticalPoints" -> points,
     "Provenance" -> <|"System" -> p["System"]["ID"], "Options" -> KeyDrop[o, "Settings"]|>|>]];

$critical = {{2, "Multiplier1"}, {-2, "Multiplier-1"}, {-1, "Resonance1:3"}, {0, "Resonance1:4"}};
energy[p_] := p["System"]["Energy"];
at[p_, e_, o_] := With[{s = atEnergy[p["System"], e]}, refine[s, First[p["Points"]], p["Period"], p["Orientation"], First[p["States"]][[s["LiftIndex"]]], p["Time"], o, <|"Source" -> "Continuation", "RequestedPeriod" -> p["Period"]|>]];
follow[p_, es_, o_] := Module[{cur = p, out = {}, next}, Do[next = at[cur, e, o]; If[! (periodicOrbitQ[next] && next["Period"] == p["Period"]), Break[]]; AppendTo[out, next]; cur = next, {e, es}]; out];

(* secant iterations that stay in the interval; every evaluation is a verified orbit *)
critical[a_, b_, {c_, name_}, o_] := Module[{ea = energy[a], eb = energy[b], lo, hi, fa = a["Trace"] - c, fb = b["Trace"] - c, e, q, ref = b, ok = True},
  {lo, hi} = MinMax[{ea, eb}];
  Do[If[Abs[fb] < 10^-9 || fa == fb, Break[]];
    e = eb - fb (eb - ea)/(fb - fa); If[! lo <= e <= hi, e = (ea + eb)/2];
    q = at[ref, e, o]; If[! periodicOrbitQ[q], ok = False; Break[]];
    {ea, fa, eb, fb} = {eb, fb, e, q["Trace"] - c}; ref = q, {12}];
  <|"Kind" -> name, "CriticalTrace" -> c, "Energy" -> If[ok, eb, Missing["NotRefined"]], "EnergyInterval" -> {lo, hi}, "TraceResidual" -> If[ok, fb, Missing["NotRefined"]], "Point" -> If[ok, First[ref["Points"]], Missing["NotRefined"]]|>];

End[];
EndPackage[];

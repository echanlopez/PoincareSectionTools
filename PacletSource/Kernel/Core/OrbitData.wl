(* ::Package:: *)
(* OrbitData: the orbit object, its construction, extension and return map. The object stores columns of numbers;
   everything that follows from them is computed when it is asked for. *)

BeginPackage["EChanLopez`PoincareSectionTools`Core`OrbitData`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`",
   "EChanLopez`PoincareSectionTools`Core`Fibre`", "EChanLopez`PoincareSectionTools`Core`Reconstruction`",
   "EChanLopez`PoincareSectionTools`Core`Integration`"}];

{orbitQ, orbitData, forOrbits, orbitSettings, lastSettings, provenance, defineObjectMessages, require, recomputedOrbit};

Begin["`Private`"];

$OrbitSchema = 1;
$seedOptions = {"CrossingDirection" -> "All", "InitialBranch" -> Automatic, "ReconstructionOptions" -> Automatic};
Options[PoincareOrbit] = Join[$seedOptions, $integrationOptions];
Options[PoincareOrbits] = Join[Options[PoincareOrbit], {"Parallel" -> False}];
Options[ExtendPoincareOrbit] = Map[# -> Inherited &, DeleteCases[Keys[$integrationOptions], WorkingPrecision]];

$statusMessages = {
  "OutsideEnergyRegion" -> "The point `1` has no real lift to the energy surface.",
  "NoRootFound" -> "No lift of the point `1` was found. The search is numerical, so a lift could exist.",
  "NoRootWithDirection" -> "The point `1` has lifts, but none on the requested branch `2`.",
  "NoRootWithCondition" -> "No lift of the point `1` on the branch `2` satisfies the condition of the section.",
  "AmbiguousLift" -> "The point `1` has several lifts on the branch `2`; choose one with \"InitialBranch\" -> {`2`, k}.",
  "TangentCrossing" -> "The flow is tangent to the section at the lift of the point `1`.",
  "EquilibriumOnSection" -> "The lift of the point `1` is an equilibrium.",
  "UndeterminedRoots" -> "The lifts of the point `1` could not be determined.",
  "UncertifiedUniqueness" -> "The lift of the point `1` could not be certified as the only one on its branch."};

Scan[Function[head, defineReconstructionMessages[head]; defineIntegrationMessages[head]; defineMessages[head, $statusMessages];
   defineMessages[head, {"dir" -> "The value of the option \"CrossingDirection\" must be \"All\", \"Positive\" or \"Negative\"; `1` was given."}]],
  {PoincareOrbit, PoincareOrbits}];
defineMessages[PoincareOrbits, {"points" -> "`1` must be a list of pairs {u, v} of real numbers.", "par" -> "The value of the option \"Parallel\" must be True or False; `1` was given."}];
defineIntegrationMessages[ExtendPoincareOrbit];

$objectMessages = {"orbit" -> "`1` is not a valid orbit object or a list of them.",
  "IncompatibleSystem" -> "The orbit belongs to a different system, section or projection.",
  "IncompatibleEnergy" -> "The orbit has the energy `2` and the system has the energy `1`.",
  "UndecidedSystem" -> "It could not be decided whether the orbit belongs to the system.",
  "sys" -> "`1` is not a valid PoincareSystem object.", "optx" -> "Unknown option `1` for `2`.", "opt" -> "The value `2` of the option `1` is not valid.",
  "intopt" -> "The value `2` of the option `1` is not valid.", "point" -> "`1` must be a pair {u, v} of real numbers.",
  "autorange" -> "The admissible region is not bounded, so the projection range cannot be chosen automatically; give it with the option \"ProjectionRange\"."};
SetAttributes[defineObjectMessages, HoldFirst];
defineObjectMessages[head_] := defineMessages[head, $objectMessages];
Scan[defineObjectMessages, {ExtendPoincareOrbit, PoincareReturnMap}];
(* the value of an option of an analysis *)
require[test_, name_, value_] := If[! TrueQ[test], fail["opt", {name, value}]];
lastSettings[orbit_] := Last[orbitData[orbit]["Segments"]]["Settings"];
provenance[orbit_, o_ : <||>] := <|"System" -> orbit["System"]["ID"], "Orbit" -> orbit["ID"], "Revision" -> orbit["Revision"], "Options" -> o|>;
defineMessages[ExtendPoincareOrbit, {"NotExtendable" -> "An orbit with the status `1` cannot be extended."}];
defineMessages[PoincareOrbitData, {"prop" -> "`1` is not a property of the orbit.", "InvalidOrbit" -> "The data do not describe a valid orbit: `1`."}];

(* ---- construction ---- *)
orbitSettings[head_, sys_, opts_] := Module[{o},
  checkOptions[head, opts];
  o = optionValues[head, opts];
  If[! systemQ[sys], fail["sys", {sys}]];
  If[! MemberQ[{"All", "Positive", "Negative"}, o["CrossingDirection"]], fail["dir", {o["CrossingDirection"]}]];
  If[! branchQ[o["InitialBranch"]], fail["branch", {o["InitialBranch"]}]];
  checkIntegration[o];
  o];
checkTime[t_] := If[! (realQ[t] && t > 0), fail["tmax", {t}]];

PoincareOrbit[sys_, uv_, tmax_, opts : OptionsPattern[]] := catchFor[PoincareOrbit, Module[{o = orbitSettings[PoincareOrbit, sys, {opts}]},
   If[! realVectorQ[uv, 2], fail["point", {uv}]];
   checkTime[tmax];
   newOrbit[PoincareOrbit, withReconstructionOptions[sys, o["ReconstructionOptions"]], uv, tmax, o]]];

(* a point that cannot be lifted does not stop the others: its place is taken by a Failure *)
PoincareOrbits[sys_, pts_, tmax_, opts : OptionsPattern[]] := catchFor[PoincareOrbits, Module[{o = orbitSettings[PoincareOrbits, sys, {opts}], s},
   If[! (ListQ[pts] && AllTrue[pts, realVectorQ[#, 2] &]), fail["points", {Short[pts]}]];
   If[! BooleanQ[o["Parallel"]], fail["par", {o["Parallel"]}]];
   checkTime[tmax];
   s = withReconstructionOptions[sys, o["ReconstructionOptions"]];
   If[TrueQ[o["Parallel"]] && Length[pts] > 1, parallelOrbits[s, pts, tmax, o],
     Map[catchFor[PoincareOrbits, newOrbit[PoincareOrbits, s, #, tmax, o]] &, pts]]]];

$main = FileNameJoin[{DirectoryName[$InputFileName, 2], "PoincareSectionTools.wl"}];
parallelOrbits[sys_, pts_, tmax_, o_] := With[{file = $main, opts = Normal[KeyTake[KeyDrop[o, "ReconstructionOptions"], Keys[Options[PoincareOrbit]]]]},
  If[$KernelCount == 0, LaunchKernels[]];
  ParallelEvaluate[If[! MemberQ[$Packages, "EChanLopez`PoincareSectionTools`"], Get[file]];];
  ParallelMap[PoincareOrbit[sys, #, tmax, opts] &, pts, DistributedContexts -> None]];

newOrbit[head_, sys_, uv_, tmax_, o_] := Module[{lift, run, prec = o[WorkingPrecision], rate},
  lift = reconstruct[sys, uv, o["InitialBranch"], o["CrossingDirection"], prec];
  If[lift["Status"] =!= "Lifted",
    fail[lift["Status"], {uv, Replace[o["InitialBranch"], {{b_, _} :> b, Automatic -> "Forward"}]}, <|"Reconstruction" -> lift|>]];
  run = integrate[sys, lift["State"], {0, tmax}, o];
  assemble[<|"ID" -> CreateUUID[], "Revision" -> 1, "System" -> sys,
     "Seed" -> KeyTake[lift, {"ProjectionPoint", "InitialBranch", "Roots", "RootReliability", "RootMethod", "FibreType", "CompatibleCandidates", "Selected", "Uniqueness", "Reliability"}],
     "CrossingDirection" -> o["CrossingDirection"], "InitialState" -> lift["State"], "InitialSectionRate" -> lift["SectionRate"],
     "Times" -> run["Times"], "States" -> run["States"], "SectionRates" -> run["SectionRates"],
     "Segments" -> {segment[run, 0, tmax, o]}, "RequestedTime" -> tmax, "ArcLength" -> run["ArcLength"]|>, head, run, o]];

segment[run_, t0_, t1_, o_] := <|"Interval" -> {N[t0], N[run["FinalTime"]]}, "RequestedTime" -> t1, "Steps" -> run["Steps"],
   "Settings" -> integrationSettings[o], "Messages" -> run["Messages"]|>;

(* D4: the initial and the final state always enter the energy error, also without crossings *)
assemble[d_, head_, run_, o_] := Module[{err, states},
  states = Join[{d["InitialState"], run["FinalState"]}, d["States"]];
  err = energyError[d["System"], states];
  If[run["Status"] === "IntegrationFailure",
    With[{a = run["FinalTime"], b = d["RequestedTime"], c = If[run["Messages"] === {}, "the step size became zero, as near a singularity", StringRiffle[run["Messages"], ", "]]}, Message[MessageName[head, "IntegrationFailure"], a, b, c]]];
  If[err > o["EnergyErrorTolerance"], With[{a = err, b = o["EnergyErrorTolerance"]}, Message[MessageName[head, "energy"], a, b]]];
  PoincareOrbitData[$OrbitSchema, KeyTake[Join[d, <|"Status" -> run["Status"], "FinalTime" -> run["FinalTime"], "FinalState" -> run["FinalState"],
     "EnergyError" -> err, "EnergyErrorTolerance" -> o["EnergyErrorTolerance"],
     "Storage" -> If[o[WorkingPrecision] === MachinePrecision, "Machine", "Arbitrary"],
     "Provenance" -> <|"PacletVersion" -> $PacletVersion, "KernelVersion" -> $VersionNumber, "Date" -> DateString["ISODateTime"]|>|>], $required]]];

(* an orbit with the same initial state and another integration, for comparisons *)
recomputedOrbit[head_, orbit_, run_, o_] := With[{d = orbitData[orbit]}, assemble[Join[KeyDrop[d, {"Status", "FinalTime", "FinalState", "EnergyError", "EnergyErrorTolerance", "Storage", "Provenance"}],
    <|"ID" -> CreateUUID[], "Revision" -> 1, "Times" -> run["Times"], "States" -> run["States"], "SectionRates" -> run["SectionRates"], "ArcLength" -> run["ArcLength"],
      "Segments" -> {segment[run, 0, d["RequestedTime"], o]}|>], head, run, o]];

(* ---- extension from the final state ---- *)
ExtendPoincareOrbit[orbits_List, dt_, opts : OptionsPattern[]] := Map[ExtendPoincareOrbit[#, dt, opts] &, orbits];
ExtendPoincareOrbit[orbit_, dt_, opts : OptionsPattern[]] := catchFor[ExtendPoincareOrbit, Module[{d, o, run, t0, t1},
   checkOptions[ExtendPoincareOrbit, {opts}];
   If[! orbitQ[orbit], fail["orbit", {Short[orbit]}]];
   checkTime[dt];
   d = orbitData[orbit];
   If[d["Status"] =!= "Completed", fail["NotExtendable", {d["Status"]}]];
   o = Join[Last[d["Segments"]]["Settings"], DeleteCases[Association[Flatten[{opts}]], Inherited]];
   checkIntegration[o];
   t0 = d["FinalTime"]; t1 = d["RequestedTime"] + dt;
   run = integrate[d["System"], d["FinalState"], {t0, t1}, o];
   assemble[Join[KeyDrop[d, {"Status", "FinalTime", "FinalState", "EnergyError", "EnergyErrorTolerance", "Storage", "Provenance"}],
      <|"Revision" -> d["Revision"] + 1, "Times" -> joined[d["Times"], run["Times"]], "States" -> joined[d["States"], run["States"]],
        "SectionRates" -> joined[d["SectionRates"], run["SectionRates"]], "ArcLength" -> d["ArcLength"] + run["ArcLength"],
        "Segments" -> Append[d["Segments"], segment[run, t0, t1, o]], "RequestedTime" -> t1|>], ExtendPoincareOrbit, run, o]]];
joined[a_, {}] := a;
joined[{}, b_] := b;
joined[a_, b_] := Join[a, b];

(* ---- the object ---- *)
$required = {"ID", "Revision", "System", "Seed", "CrossingDirection", "InitialState", "InitialSectionRate", "Times", "States", "SectionRates",
   "Segments", "RequestedTime", "ArcLength", "Status", "FinalTime", "FinalState", "EnergyError", "EnergyErrorTolerance", "Storage", "Provenance"};
orbitQ[PoincareOrbitData[_Integer, d_Association]] := KeyExistsQ[d, "ID"] && KeyExistsQ[d, "States"] && systemQ[d["System"]];
orbitQ[_] := False;
orbitData[PoincareOrbitData[_Integer, d_Association]] := d;

(* applies f to an orbit, or to each orbit of a list, after checking that it belongs to the system *)
forOrbits[head_, sys_, orbits_List, f_] := Map[forOrbits[head, sys, #, f] &, orbits];
forOrbits[head_, sys_, orbit_, f_] := catchFor[head,
   If[! orbitQ[orbit], fail["orbit", {Short[orbit]}]];
   If[sys =!= None, If[! systemQ[sys], fail["sys", {Short[sys]}]]; requireCompatible[sys, orbitData[orbit]["System"]]];
   f[orbit]];

(* quantities computed on demand; a revision never changes, so the cache cannot become stale *)
$cache = <||>;
$derived = <|
  "ConditionValues" -> Function[d, Map[conditionQ[d["System"], #] &, d["States"]]],
  "CrossingSigns" -> Function[d, Sign[d["SectionRates"]]],
  "SectionMask" -> Function[d, MapThread[And, {get[d, "ConditionValues"], Map[directionQ[d["CrossingDirection"]], get[d, "CrossingSigns"]]}]],
  (* a packed array: the front end draws it more than four times faster *)
  "Section" -> Function[d, Developer`ToPackedArray[projected[d["System"], Pick[d["States"], get[d, "SectionMask"]]], Real]],
  "SectionTimes" -> Function[d, Pick[d["Times"], get[d, "SectionMask"]]],
  "ReturnMask" -> Function[d, With[{s = Sign[d["InitialSectionRate"]]}, MapThread[#1 && #2 == s &, {get[d, "ConditionValues"], get[d, "CrossingSigns"]}]]],
  "ReturnMapStates" -> Function[d, Prepend[Pick[d["States"], get[d, "ReturnMask"]], d["InitialState"]]],
  "ReturnMapPoints" -> Function[d, projected[d["System"], get[d, "ReturnMapStates"]]],
  "ReturnMapTimes" -> Function[d, Prepend[Pick[d["Times"], get[d, "ReturnMask"]], 0.]],
  "ReturnTimes" -> Function[d, Differences[get[d, "ReturnMapTimes"]]],
  "ReturnTimeStatistics" -> Function[d, With[{r = get[d, "ReturnTimes"]}, If[Length[r] >= 2,
      <|"Mean" -> Mean[r], "Min" -> Min[r], "Max" -> Max[r], "StandardDeviation" -> StandardDeviation[r]|>, Missing["TooFewReturns"]]]],
  "ConsecutiveDistances" -> Function[d, Map[Norm, wrap[d["System"], Differences[get[d, "ReturnMapPoints"]]]]],
  "ProjectionPoint" -> Function[d, d["Seed"]["ProjectionPoint"]],
  "RelativeEnergyError" -> Function[d, If[N[d["System"]["Energy"]] == 0, Missing["ZeroEnergy"], d["EnergyError"]/Abs[N[d["System"]["Energy"]]]]],
  "IntegrationQuality" -> Function[d, If[d["EnergyError"] > d["EnergyErrorTolerance"], "Poor", "Acceptable"]],
  "Reliability" -> Function[d, If[d["Status"] === "IntegrationFailure" || d["EnergyError"] > d["EnergyErrorTolerance"], "Estimated", weakest[{d["Seed"]["Reliability"], "NumericallyValidated"}]]],
  "IntegrationMetadata" -> Function[d, With[{s = Last[d["Segments"]]["Settings"]}, <|"Method" -> OptionValue[ndsolveOptions[s], Method], "PrecisionGoal" -> s[PrecisionGoal],
      "AccuracyGoal" -> s[AccuracyGoal], "WorkingPrecision" -> s[WorkingPrecision], "MaxStepSize" -> s[MaxStepSize], "EscapeRadius" -> s["EscapeRadius"],
      "Steps" -> Total[Lookup[d["Segments"], "Steps"]], "Segments" -> Length[d["Segments"]], "RequestedTime" -> d["RequestedTime"], "FinalTime" -> d["FinalTime"],
      "EnergyError" -> d["EnergyError"], "RelativeEnergyError" -> get[d, "RelativeEnergyError"], "EnergyErrorTolerance" -> d["EnergyErrorTolerance"],
      "IntegrationQuality" -> get[d, "IntegrationQuality"], "Messages" -> DeleteDuplicates[Flatten[Lookup[d["Segments"], "Messages"]]]|>]],
  "Summary" -> Function[d, <|"Status" -> d["Status"], "Energy" -> d["System"]["Energy"], "ProjectionPoint" -> d["Seed"]["ProjectionPoint"], "Crossings" -> Length[d["Times"]],
      "Returns" -> Length[get[d, "ReturnTimes"]], "FinalTime" -> d["FinalTime"], "EnergyError" -> d["EnergyError"], "Reliability" -> get[d, "Reliability"]|>]
|>;
directionQ["All"] := (True &);
directionQ["Positive"] := (# > 0 &);
directionQ["Negative"] := (# < 0 &);

get[d_, p_] := Which[KeyExistsQ[d, p], d[p], KeyExistsQ[$derived, p], bounded[$cache, {d["ID"], d["Revision"], p}, 4096, $derived[p][d]], True, Message[PoincareOrbitData::prop, p]; Missing["UnknownProperty", p]];

(o : PoincareOrbitData[_Integer, d_Association])["Properties"] := Sort[Join[Keys[d], Keys[$derived], {"Properties"}]];
(o : PoincareOrbitData[_Integer, d_Association])[p_String] := get[d, p];
(o : PoincareOrbitData[_Integer, d_Association])[p : {___String}] := AssociationMap[get[d, #] &, p];

PoincareOrbitData /: Normal[PoincareOrbitData[s_Integer, d_Association]] :=
  Join[<|"Type" -> "PoincareOrbitData", "SchemaVersion" -> s|>, d, <|"System" -> Normal[d["System"]]|>];

(* the inverse of Normal; the data are checked before they become an orbit *)
PoincareOrbitData[a_Association] := catchFor[PoincareOrbitData, Module[{d = KeyDrop[a, {"Type", "SchemaVersion"}], n, sys, bad},
   bad[why_] := fail["InvalidOrbit", {why}];
   If[Lookup[a, "SchemaVersion", 0] =!= $OrbitSchema, bad["unknown schema version"]];
   If[Sort[Keys[d]] =!= Sort[$required], bad["missing or unknown keys"]];
   sys = If[systemQ[d["System"]], d["System"], Quiet[PoincareSystem[d["System"]]]];
   If[! systemQ[sys], bad["the system is not valid"]];
   n = Length[d["Times"]];
   If[! (VectorQ[d["Times"], realQ] && VectorQ[d["SectionRates"], realQ] && Length[d["SectionRates"]] == n && Length[d["States"]] == n &&
        (n == 0 || (MatrixQ[d["States"], realQ] && Dimensions[d["States"]] === {n, 4}))), bad["the columns have different lengths or are not real"]];
   If[n > 1 && Min[Differences[d["Times"]]] <= 0, bad["the crossing times do not increase"]];
   If[! (realVectorQ[d["InitialState"], 4] && realVectorQ[d["FinalState"], 4] && realQ[d["FinalTime"]]), bad["the initial or the final state is not valid"]];
   If[Max[Abs[energyError[sys, {d["InitialState"], d["FinalState"]}]]] > 2 d["EnergyError"] + 10^-9 (1 + Abs[N[sys["Energy"]]]), bad["the states do not have the energy of the system"]];
   PoincareOrbitData[$OrbitSchema, KeyTake[Append[d, "System" -> sys], $required]]]];

(* ---- return map ---- *)
PoincareReturnMap[orbit_] := forOrbits[PoincareReturnMap, None, orbit, returnMap];
PoincareReturnMap[sys_, orbit_] := forOrbits[PoincareReturnMap, sys, orbit, returnMap];
returnMap[orbit_] := With[{p = orbit["ReturnMapPoints"]}, <|"Type" -> "PoincareReturnMap", "Status" -> orbit["Status"], "Reliability" -> orbit["Reliability"],
   "Points" -> p, "States" -> orbit["ReturnMapStates"], "Times" -> orbit["ReturnMapTimes"], "ReturnTimes" -> orbit["ReturnTimes"],
   "Pairs" -> If[Length[p] < 2, {}, Transpose[{Most[p], Rest[p]}]],
   "Provenance" -> <|"System" -> orbit["System"]["ID"], "Orbit" -> orbit["ID"], "Revision" -> orbit["Revision"]|>|>];

(* ---- display ---- *)
icon[o_] := With[{p = Take[o["Section"], UpTo[500]]}, If[p === {}, None, Graphics[{AbsolutePointSize[1.2], RGBColor[0.12, 0.3, 0.55], Point[N[p]]}, AspectRatio -> 1, ImageSize -> 48, Frame -> True, FrameTicks -> None, PlotRangePadding -> Scaled[0.06]]]];
PoincareOrbitData /: MakeBoxes[o : PoincareOrbitData[_Integer, d_Association], form : (StandardForm | TraditionalForm)] /; orbitQ[o] :=
  summaryBox[PoincareOrbitData, o, icon[o],
   {{"Status", d["Status"]}, {"Energy", d["System"]["Energy"]}, {"Crossings", Length[d["Times"]]}, {"Final time", d["FinalTime"]}},
   {{"Initial point", d["Seed"]["ProjectionPoint"]}, {"Energy error", ScientificForm[d["EnergyError"], 3]}, {"Reliability", o["Reliability"]}, {"Revision", d["Revision"]}}, form];

End[];
EndPackage[];

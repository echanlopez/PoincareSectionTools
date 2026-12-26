(* System, reconstruction, integration, orbit object and return map *)
Get[FileNameJoin[{DirectoryName[$TestFileName], "Systems.wl"}]];

(* ---- PoincareSystem ---- *)
VerificationTest[With[{s = hh[1/8]}, {s["CanonicalPairs"], s["CanonicalPairsReliability"], s["AreaPreservingProjection"], s["SymplecticMatrix"]}],
  {{{1, 2}, {3, 4}}, "Exact", True, {{0, 1, 0, 0}, {-1, 0, 0, 0}, {0, 0, 0, 1}, {0, 0, -1, 0}}}, TestID -> "System-CanonicalPairs"];
VerificationTest[hh[1/8, {px[t], py[t]}]["AreaPreservingProjection"], False, TestID -> "System-ProjectionNotAreaPreserving"];
VerificationTest[
  hh[1/8]["ID"] === PoincareSystem[{q1'[t] == p1[t], p1'[t] == -q1[t] - 2 q1[t] q2[t], q2'[t] == p2[t], p2'[t] == -q2[t] - q1[t]^2 + q2[t]^2},
     (p1[t]^2 + p2[t]^2 + q1[t]^2 + q2[t]^2)/2 + q1[t]^2 q2[t] - q2[t]^3/3, 1/8, t, q1[t], {q2[t], p2[t]}]["ID"],
  True, TestID -> "System-IdentityDoesNotDependOnNames"];
VerificationTest[With[{s = hh[1/8]}, {PoincareSystem[s, "ProjectionRange" -> {{-1, 1}, {-2, 2}}]["ID"] === s["ID"], PoincareSystem[s, "ProjectionRange" -> {{-1, 1}, {-2, 2}}]["ProjectionRange"], s["ProjectionRange"]}],
  {True, {{-1, 1}, {-2, 2}}, Automatic}, TestID -> "System-RangeIsNotPartOfTheIdentity"];
VerificationTest[hh[1/8]["ID"] === hh[1/9]["ID"], False, TestID -> "System-IdentityDependsOnEnergy"];
VerificationTest[PoincareSystem[Normal[swing[0.84]]] === swing[0.84], True, TestID -> "System-NormalRoundTrip"];
VerificationTest[PoincareSystem[Append[Normal[hh[1/8]], "Energy" -> 1/7]], _Failure, {PoincareSystem::invalid}, SameTest -> MatchQ, TestID -> "System-NormalAltered"];
VerificationTest[PoincareSystem[{x'[t] == px[t], px'[t] == -x[t], y'[t] == py[t], py'[t] == -y[t]}, Function[q, (q[[1]]^2 + q[[2]]^2 + q[[3]]^2 + q[[4]]^2)/2], 1, t, x[t], {y[t], py[t]}]["ID"] === osc[1]["ID"],
  True, TestID -> "System-HamiltonianAsFunction"];
VerificationTest[PoincareSystem[{x'[t] == px[t], px'[t] == -x[t] - px[t], y'[t] == py[t], py'[t] == -y[t]}, (x[t]^2 + px[t]^2 + y[t]^2 + py[t]^2)/2, 1, t, x[t], {y[t], py[t]}],
  _Failure, {PoincareSystem::nocons}, SameTest -> MatchQ, TestID -> "System-NotConserved"];
VerificationTest[hh[1/8, {x[t], py[t]}], _Failure, {PoincareSystem::proj}, SameTest -> MatchQ, TestID -> "System-InvalidVariables"];
VerificationTest[hh[1/8, {y[t], py[t]}, "ReconstructionOptions" -> {"LiftDomain" -> {1, -1}}], _Failure, {PoincareSystem::recopt}, SameTest -> MatchQ, TestID -> "System-InvalidReconstructionOptions"];

(* ---- reconstruction ---- *)
VerificationTest[With[{i = PoincareInitialState[hh[0.1073], {0.2, 0.13}]}, {i["Status"], i["Reliability"], Abs[i["State"][[2]] - 0.403773864103824] < 10^-14}],
  {"Lifted", "Exact", True}, TestID -> "Lift-Quadratic"];
VerificationTest[PoincareInitialState[hh[0.1073], {0.5, 0.5}]["Status"], "OutsideEnergyRegion", TestID -> "Lift-Outside"];
VerificationTest[With[{i = PoincareInitialState[hh[1/8, {px[t], py[t]}], {0.1, 0.05}]},
   {i["Status"], i["RootReliability"], Max[Abs[i["Roots"] - Sort[y /. NSolve[y^2/2 - y^3/3 + (0.1^2 + 0.05^2)/2 == 1/8, y, Reals]]]] < 10^-12, Lookup[i["Candidates"], "Branch"]}],
  {"AmbiguousLift", "Exact", True, {"Forward", "Forward", "Forward"}}, TestID -> "Lift-AmbiguousCubic"];
VerificationTest[With[{i = PoincareInitialState[hh[1/8, {px[t], py[t]}], {0.1, 0.05}, "InitialBranch" -> {"Forward", 2}]}, {i["Status"], i["Uniqueness"], i["State"][[3]] == i["Roots"][[2]]}],
  {"Lifted", "ExplicitChoice", True}, TestID -> "Lift-ExplicitBranch"];
VerificationTest[With[{i = PoincareInitialState[hh[1/8, {px[t], py[t]}], {0.1, 0.05}, "InitialBranch" -> "Legacy"]}, {i["Status"], i["Uniqueness"], i["State"][[3]] == i["Roots"][[2]], Length[i["CompatibleCandidates"]]}],
  {"Lifted", "LegacyRule", True, 3}, TestID -> "Lift-LegacyRecordsAmbiguity"];
VerificationTest[Map[PoincareInitialState[hh[1/8], #]["State"] === PoincareInitialState[hh[1/8], #, "InitialBranch" -> "Legacy"]["State"] &, {{-0.25, 0.}, {0.1, 0.}, {0., 0.3}}],
  {True, True, True}, TestID -> "Lift-DefaultMatchesLegacy"];
VerificationTest[With[{a = PoincareInitialState[hh[1/8], {0.1, 0.}], b = PoincareInitialState[hh[1/8], {0.1, 0.}, "InitialBranch" -> "Backward"]}, a["State"] - b["State"] == 2 a["State"] {0, 1, 0, 0}],
  True, TestID -> "Lift-Backward"];
VerificationTest[PoincareInitialState[interior[1], {0, 0}][[{"Status", "Roots"}]], <|"Status" -> "EquilibriumOnSection", "Roots" -> {0.}|>, TestID -> "Lift-InteriorDiscriminantPoint"];
VerificationTest[PoincareInitialState[osc[1, 1/2], {3/5, 4/5}]["Status"], "TangentCrossing", TestID -> "Lift-TangentOnDiscriminant"];
VerificationTest[PoincareInitialState[hh[1/8], {0.1, 0.}, "InitialBranch" -> "Up"], _Failure, {PoincareInitialState::branch}, SameTest -> MatchQ, TestID -> "Lift-InvalidBranch"];
VerificationTest[PoincareInitialState[hh[1/8], {0.1, a}], _Failure, {PoincareInitialState::point}, SameTest -> MatchQ, TestID -> "Lift-InvalidPoint"];
(* D8: the chart tolerance of the system is used by the derivative of the lift *)
VerificationTest[Block[{f = EChanLopez`PoincareSectionTools`Core`Reconstruction`liftDerivative, s = {0., 0.1, 1.*^-5, 0.4}, o},
   o[tol_] := hh[1/8, {y[t], py[t]}, "ReconstructionOptions" -> {"ChartTolerance" -> tol}];
   {MissingQ[f[o[10^-6], {0., 1.*^-5, 0.1, 0.4}]], MissingQ[f[o[10^-4], {0., 1.*^-5, 0.1, 0.4}]]}], {False, True}, TestID -> "D8-ChartToleranceIsUsed"];

(* ---- orbits ---- *)
VerificationTest[orbit1["Section"], {{-0.19864520754458542, -0.23666259621975824}, {0.002450074004688884, 0.03629979029632063}, {-0.25621259622085024, 0.07480502645786602},
   {0.07232977440252576, -0.09489846872562989}, {-0.07023801214446579, 0.3445089823321276}, {0.3017830051076804, -0.15530203983902585}},
  SameTest -> (Max[Abs[#1 - #2]] < 10^-6 &), TestID -> "Orbit-AllCrossings"];
VerificationTest[With[{o = PoincareOrbit[hh[0.1073], {0.2, 0.13}, 20, "CrossingDirection" -> "Positive"], p = PoincareOrbit[hh[0.1073, {y[t], py[t]}, "SectionCondition" -> px > 0], {0.2, 0.13}, 20]}, {o["Section"] === p["Section"], Length[o["Section"]]}],
  {True, 3}, TestID -> "Orbit-DirectionAndCondition"];
VerificationTest[With[{o = PoincareOrbit[hh[0.1073], {0.2, 0.13}, 100, "CrossingDirection" -> "Negative"]}, {o["InitialSectionRate"] > 0, Length[o["Section"]] == Count[o["CrossingSigns"], -1]}],
  {True, True}, TestID -> "Orbit-BranchDoesNotDependOnDirection"];
VerificationTest[PoincareReturnMap[PoincareOrbit[osc[Sqrt[2]], {0.3, 0.2}, 50]]["ReturnTimes"], ConstantArray[2. Pi, 7], SameTest -> (Max[Abs[#1 - #2]] < 10^-9 &), TestID -> "ReturnMap-Times"];
(* the return map of the oscillator is a linear rotation known in closed form *)
VerificationTest[With[{m = PoincareReturnMap[PoincareOrbit[osc[Sqrt[2]], {0.3, 0.2}, 50]], th = 2. Pi Sqrt[2]},
   Max[Abs[m["Pairs"][[All, 2]] - m["Pairs"][[All, 1]] . Transpose[{{Cos[th], Sin[th]/Sqrt[2]}, {-Sqrt[2] Sin[th], Cos[th]}}]]] < 10^-9], True, TestID -> "ReturnMap-ExactRotation"];
VerificationTest[With[{o = PoincareOrbit[hh[1/8], {0.1, 0.05}, 300]}, {o["EnergyError"] < 10^-11, o["IntegrationQuality"], Max[Abs[o["States"][[All, 1]]]] < 10^-9, o["Reliability"]}],
  {True, "Acceptable", True, "NumericallyValidated"}, TestID -> "Orbit-EnergyAndSection"];
(* D4: the final state enters the energy error also when there are no crossings *)
VerificationTest[With[{o = PoincareOrbit[hh[1/8], {0.1, 0.05}, 0.5, AccuracyGoal -> 4, PrecisionGoal -> 4, "IntegrationMethod" -> "ExplicitEuler", "EnergyErrorTolerance" -> 1]},
   {o["Times"], o["EnergyError"] > 10^-8, Abs[o["EnergyError"] - Abs[(#.# &[o["FinalState"]])/2 + #1^2 #3 - #3^3/3 - 1/8 & @@ o["FinalState"]]] >= 0}], {{}, True, True}, TestID -> "D4-EnergyErrorWithoutCrossings"];
VerificationTest[PoincareOrbit[hh[1/8], {0.1, 0.05}, 5, AccuracyGoal -> 3, PrecisionGoal -> 3, "IntegrationMethod" -> "ExplicitEuler"]["IntegrationQuality"], "Poor", {PoincareOrbit::energy}, TestID -> "Orbit-PoorEnergyIsReported"];
VerificationTest[PoincareOrbit[hh[1/8, {px[t], py[t]}], {0.1, 0.05}, 10], Failure["AmbiguousLift", _], {PoincareOrbit::AmbiguousLift}, SameTest -> MatchQ, TestID -> "Orbit-AmbiguousSeed"];
VerificationTest[Map[Head, Quiet[PoincareOrbits[hh[0.1073], {{0.2, 0.13}, {0.5, 0.5}, {0.3, 0.}}, 20]]], {PoincareOrbitData, Failure, PoincareOrbitData}, TestID -> "Orbits-FailureDoesNotStopTheOthers"];
VerificationTest[With[{o = PoincareOrbit[hh[1/5], {-0.2, 0.4}, 500, "EscapeRadius" -> 5]}, {o["Status"], Max[Abs[o["FinalState"]]] > 4.99, o["FinalTime"] < 500}], {"Escaped", True, True}, TestID -> "Orbit-Escape"];
VerificationTest[With[{o = PoincareOrbit[hh[1/8], {1/10, 1/20}, 20, WorkingPrecision -> 30, AccuracyGoal -> 20, PrecisionGoal -> 20]}, {o["Storage"], o["EnergyError"] < 10^-17, Accuracy[o["States"]] > 25}],
  {"Arbitrary", True, True}, TestID -> "Orbit-WorkingPrecision"];
VerificationTest[PoincareOrbit[hh[1/8], {0.1, 0.05}, -3], _Failure, {PoincareOrbit::tmax}, SameTest -> MatchQ, TestID -> "Orbit-InvalidTime"];
VerificationTest[PoincareOrbit[hh[1/8], {0.1, 0.05}, 3, "CrossingDirection" -> "Up"], _Failure, {PoincareOrbit::dir}, SameTest -> MatchQ, TestID -> "Orbit-InvalidDirection"];
VerificationTest[PoincareOrbit[hh[1/8], {0.1, 0.05}, 3, "Foo" -> 1], _Failure, {PoincareOrbit::optx}, SameTest -> MatchQ, TestID -> "Orbit-UnknownOption"];

(* ---- extension ---- *)
VerificationTest[With[{a = ExtendPoincareOrbit[orbit1, 30], b = PoincareOrbit[hh[0.1073], {0.2, 0.13}, 50]},
   {a["ID"] === orbit1["ID"], a["Revision"], a["RequestedTime"], Length[a["Times"]] == Length[b["Times"]], Max[Abs[a["States"] - b["States"]]] < 10^-8, Abs[a["ArcLength"] - b["ArcLength"]] < 10^-8, Take[a["States"], Length[orbit1["States"]]] === orbit1["States"]}],
  {True, 2, 50, True, True, True, True}, TestID -> "Extend-MatchesASingleIntegration"];
VerificationTest[Lookup[ExtendPoincareOrbit[orbit1, 5, MaxStepSize -> 0.05]["Segments"], "Settings"][[All, Key[MaxStepSize]]], {0.1, 0.05}, TestID -> "Extend-SettingsAreInherited"];
VerificationTest[ExtendPoincareOrbit[PoincareOrbit[hh[1/5], {-0.2, 0.4}, 500, "EscapeRadius" -> 5], 10], _Failure, {ExtendPoincareOrbit::NotExtendable}, SameTest -> MatchQ, TestID -> "Extend-Escaped"];

(* ---- the object ---- *)
VerificationTest[PoincareOrbitData[Normal[orbit1]] === orbit1, True, TestID -> "Object-NormalRoundTrip"];
VerificationTest[BinaryDeserialize[BinarySerialize[orbit1]] === orbit1, True, TestID -> "Object-WXFRoundTrip"];
VerificationTest[PoincareOrbitData[Append[Normal[orbit1], "FinalState" -> {0, 0, 0, 3}]], Failure["InvalidOrbit", _], {PoincareOrbitData::InvalidOrbit}, SameTest -> MatchQ, TestID -> "Object-WrongEnergyIsRejected"];
VerificationTest[PoincareOrbitData[Append[Normal[orbit1], "Times" -> Reverse[orbit1["Times"]]]], Failure["InvalidOrbit", _], {PoincareOrbitData::InvalidOrbit}, SameTest -> MatchQ, TestID -> "Object-WrongTimesAreRejected"];
VerificationTest[orbit1["Foo"], _Missing, {PoincareOrbitData::prop}, SameTest -> MatchQ, TestID -> "Object-UnknownProperty"];
VerificationTest[AllTrue[DeleteCases[orbit1["Properties"], "Properties"], FreeQ[orbit1[#], $Failed | Missing["UnknownProperty", _]] &], True, TestID -> "Object-AllProperties"];
VerificationTest[Map[Developer`PackedArrayQ, Values[orbit1[{"Times", "States", "SectionRates"}]]], {True, True, True}, TestID -> "Object-PackedColumns"];
VerificationTest[Module[{c := EChanLopez`PoincareSectionTools`Core`Integration`$integrationCount, n, o = orbit1}, n = c; o /@ {"Section", "ReturnMapPoints", "ReturnTimeStatistics", "Summary"}; PoincareReturnMap[o]; c - n], 0, TestID -> "Object-PropertiesDoNotIntegrate"];
VerificationTest[Head[ToBoxes[orbit1]] =!= RowBox && FreeQ[ToBoxes[hh[1/8]], $Failed], True, TestID -> "Object-SummaryBox"];

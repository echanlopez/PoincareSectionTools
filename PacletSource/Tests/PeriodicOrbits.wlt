(* Candidates, periodic orbits, monodromy, stability and validation *)
Get[FileNameJoin[{DirectoryName[$TestFileName], "Systems.wl"}]];
po[s_, z_, k_, opts___] := First[PoincarePeriodicOrbits[s, {z, k}, opts]["Orbits"], None];
$hh1 = po[hh[0.1073], {0.3, 0.}, 1]; $hh2 = po[hh[0.1073], {-0.15, 0.}, 1];

(* the return map of two oscillators with frequencies 1 and w is a rotation, known in closed form *)
VerificationTest[With[{w = Sqrt[2], th = 2. Pi Sqrt[2]}, With[{p = po[osc[w], {0.05, 0.02}, 1]},
    {Norm[First[p["Points"]]] < 10^-8, Max[Abs[p["MonodromyMatrix"] - {{Cos[th], Sin[th]/Sqrt[2]}, {-Sqrt[2] Sin[th], Cos[th]}}]] < 10^-8, Abs[p["RotationNumber"] + Sqrt[2] - 1] < 10^-8, p["Classification"]}]],
  {True, True, True, "Elliptic"}, TestID -> "PeriodicOrbit-ExactMonodromy"];
VerificationTest[With[{p = po[osc[1], {0.3, 0.2}, 1]}, {p["NewtonIterations"], Max[Abs[p["MonodromyMatrix"] - IdentityMatrix[2]]] < 10^-8, p["Classification"]}], {0, True, "Parabolic"}, TestID -> "PeriodicOrbit-Isotropic"];
VerificationTest[{po[osc[3/2], {0.3, 0.2}, 4][[{"RequestedPeriod", "Period"}]], po[osc[3/2], {0., 0.}, 2][[{"Period", "Classification"}]]},
  {<|"RequestedPeriod" -> 4, "Period" -> 2|>, <|"Period" -> 1, "Classification" -> "InverseParabolic"|>}, TestID -> "PeriodicOrbit-MinimalPeriod"];
VerificationTest[Map[Join[First[#["Points"]], {#["Time"], #["Trace"]}] &, {$hh1, $hh2}],
  {{0.2838617445826858, 0., 6.100052236773265, -0.1826046851985208}, {-0.15762017589001626, 0., 6.826946703958618, 3.209505760446808}}, SameTest -> (Max[Abs[#1 - #2]] < 10^-8 &), TestID -> "PeriodicOrbit-HenonHeiles"];
VerificationTest[Map[{#["SymplecticDefect"] < 10^-9, #["FlowMultiplierDiscrepancy"] < 10^-8, #["LinearStability"], Abs[#["GreeneResidue"] - (2 - #["Trace"])/4] < 10^-15} &, {$hh1, $hh2}],
  {{True, True, "LinearlyStable", True}, {True, True, "Unstable", True}}, TestID -> "PeriodicOrbit-Symplectic"];
(* the trace does not depend on the coordinates of the section *)
VerificationTest[With[{b = po[hh[0.1073, {px[t], py[t]}], {0.386, 0.}, 1, "InitialBranch" -> {"Forward", 2}]}, {Abs[$hh1["Trace"] - b["Trace"]] < 10^-8, Abs[b["InducedForm"][[1, 2]]] > 1.5, Abs[b["Determinant"] - 1] < 10^-9, b["Basis"]}],
  {True, True, True, "SymplecticTrace"}, TestID -> "PeriodicOrbit-ChartInvariance"];
VerificationTest[With[{r = PoincarePeriodicOrbits[hh[0.1073, {y[t], px[t]}], {{0.2838617, 0.386}, 1}]}, {r["Status"], r["Orbits"], Length[r["Rejected"]]}], {"NoneFound", {}, 1}, TestID -> "PeriodicOrbit-Fold"];
VerificationTest[Map[PoincareMonodromyValidation[#, Method -> "FiniteDifferences"]["RelativeDifference"] < 10^-7 &, {$hh1, $hh2}], {True, True}, TestID -> "Validation-FiniteDifferences"];
VerificationTest[Map[With[{v = PoincareMonodromyValidation[#]}, {v["Status"], 0 < v["RelativeDifference"] < 10^-7, Length[v["Levels"]]}] &, {$hh1, $hh2}], {{"Computed", True, 5}, {"Computed", True, 5}}, TestID -> "Validation-ToleranceRefinement"];
VerificationTest[Keys[PoincareMonodromyValidation[$hh1]] === Keys[PoincareMonodromyValidation[$hh1, Method -> "FiniteDifferences"]], True, TestID -> "Validation-SameStructure"];

(* candidates come from stored data, and their refinement gives the known orbits *)
VerificationTest[With[{o = PoincareOrbits[swing[0.84], {{0.33, 0.05}, {-0.47, 0.02}}, 300]}, Sort[Map[First[First[#["Points"]]] &, Flatten[Lookup[PoincarePeriodicOrbits[o, "ProjectionRange" -> {{-0.68, 0.68}, {-1.3, 1.3}}], "Orbits"]]]]],
  {-0.47569488800778315, 0.3126235648992672}, SameTest -> (Max[Abs[#1 - #2]] < 10^-8 &), TestID -> "PeriodicOrbit-SwingSpring"];
VerificationTest[Module[{o = PoincareOrbit[hh[0.1073], {0.3, 0.}, 100], n, c, count := EChanLopez`PoincareSectionTools`Core`Integration`$integrationCount}, n = count; c = PoincarePeriodicOrbitCandidates[o]; {count - n, c["Status"], PoincarePeriodicOrbits[c]["Orbits"][[All, "Points"]] === PoincarePeriodicOrbits[o]["Orbits"][[All, "Points"]]}],
  {0, "Found", True}, TestID -> "Candidates-DoNotIntegrate"];

(* D7: the working precision and the method of the caller are used *)
VerificationTest[With[{p = po[hh[1073/10000], {3/10, 0}, 1, WorkingPrecision -> 30, "VariationalPrecisionGoal" -> 20, "NewtonTolerance" -> 10^-18]}, {Precision[p["Trace"]] > 15, Abs[p["Trace"] - $hh1["Trace"]] < 10^-9, p["SymplecticDefect"] < 10^-16, p["Options"]["Settings"][WorkingPrecision]}],
  {True, True, True, 30}, TestID -> "D7-WorkingPrecisionInMonodromy"];
VerificationTest[With[{o = PoincareOrbit[hh[0.1073], {0.29, 0.}, 60, "IntegrationMethod" -> "LSODA"]}, Union[Map[#["Options"]["Settings"]["IntegrationMethod"] &, PoincarePeriodicOrbits[o]["Orbits"]]]], {"LSODA"}, TestID -> "D7-MethodIsInherited"];

(* the matrix at a point that is not periodic is the Jacobian of the map there *)
VerificationTest[With[{m = PoincareMonodromyMatrix[osc[Sqrt[2]], {0.3, 0.2}, 2], th = 4. Pi Sqrt[2]}, {Max[Abs[m["Matrix"] - {{Cos[th], Sin[th]/Sqrt[2]}, {-Sqrt[2] Sin[th], Cos[th]}}]] < 10^-8, m["ClosingDistance"] > 0.1, Norm[m["Image"] - m["Matrix"] . {0.3, 0.2}] < 10^-8}], {True, True, True}, TestID -> "Matrix-AtAnyPoint"];
VerificationTest[PoincareMonodromyMatrix[$hh1]["Matrix"] === $hh1["MonodromyMatrix"], True, TestID -> "Matrix-OfAnOrbit"];
VerificationTest[Map[PoincarePeriodicOrbitStability[#, {{0, 1}, {-1, 0}}]["Classification"] &, {{{2, 0}, {0, 1/2}}, {{-2, 0}, {0, -1/2}}, {{0, 1}, {-1, 0}}, {{1, 1}, {0, 1}}, {{-1, 1}, {0, -1}}}],
  {"Hyperbolic", "InverseHyperbolic", "Elliptic", "Parabolic", "InverseParabolic"}, TestID -> "Stability-Matrices"];
VerificationTest[PoincarePeriodicOrbitStability[{{1/2, 0}, {0, 1/2}}, {{0, 1}, {-1, 0}}][[{"Classification", "LinearStability", "Note"}]], <|"Classification" -> Missing["UnverifiedSymplecticStructure"], "LinearStability" -> "Contracting", "Note" -> "SymplecticDefect"|>, TestID -> "Stability-NotSymplectic"];
VerificationTest[PoincarePeriodicOrbits[hh[0.1073], {{0.3, 0.}, 0}], _Failure, {PoincarePeriodicOrbits::period}, SameTest -> MatchQ, TestID -> "PeriodicOrbit-InvalidPeriod"];
VerificationTest[PoincarePeriodicOrbits[orbit1, "NewtonTolerance" -> -1], _Failure, {PoincarePeriodicOrbits::opt}, SameTest -> MatchQ, TestID -> "PeriodicOrbit-InvalidOption"];
VerificationTest[PoincarePeriodicOrbits[hh[1/8], orbit1], Failure["IncompatibleEnergy", _], {PoincarePeriodicOrbits::IncompatibleEnergy}, SameTest -> MatchQ, TestID -> "PeriodicOrbit-IncompatibleSystem"];

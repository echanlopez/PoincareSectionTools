(* Sections and projections given by expressions, periodic coordinates and conditions *)
Get[FileNameJoin[{DirectoryName[$TestFileName], "Systems.wl"}]];

(* a section parallel to a coordinate plane; its crossings agree with a direct integration *)
s05 = PoincareSystem[{x'[t] == px[t], px'[t] == -x[t] - 2 x[t] y[t], y'[t] == py[t], py'[t] == -y[t] - x[t]^2 + y[t]^2}, (px[t]^2 + py[t]^2 + x[t]^2 + y[t]^2)/2 + x[t]^2 y[t] - y[t]^3/3, 1/8, t, x[t] == 1/20, {y[t], py[t]}];
VerificationTest[With[{o = PoincareOrbit[s05, {0.1, 0.05}, 100]}, {s05["Section"]["Value"], Max[Abs[o["States"][[All, 1]] - 1/20]] < 10^-10, o["EnergyError"] < 10^-11}], {1/20, True, True}, TestID -> "Section-Equation"];
VerificationTest[PoincareSystem[{x'[t] == px[t], px'[t] == -x[t], y'[t] == py[t], py'[t] == -y[t]}, (x[t]^2 + px[t]^2 + y[t]^2 + py[t]^2)/2, 1, t, 2 x[t] == 0, {y[t], py[t]}]["ID"] === osc[1]["ID"], True, TestID -> "Section-LinearFunctionIsNormalized"];

(* at energy 4.5 the slow mode of the double square pendulum is a fixed point at (34.894, 18.006) degrees; this checks the lift
   through an angle and a velocity in degrees *)
VerificationTest[With[{o = PoincareOrbit[doubleSquare[4.5], {34.894, 18.006}, 300]}, {Max[Map[Norm[# - {34.894, 18.006}] &, o["Section"]]] < 0.01, o["EnergyError"] < 10^-10}], {True, True}, TestID -> "DoubleSquare-FixedPoint"];
$ds = First[PoincarePeriodicOrbits[doubleSquare[4.5], {{34.894, 18.006}, 1}]["Orbits"]];
VerificationTest[{$ds["Period"], $ds["Classification"], $ds["SymplecticDefect"] < 10^-8, PoincareMonodromyValidation[$ds, Method -> "FiniteDifferences"]["RelativeDifference"] < 10^-6}, {1, "Elliptic", True, True}, TestID -> "DoubleSquare-Monodromy"];
(* the trace is the same in the canonical plane *)
VerificationTest[With[{s = First[$ds["States"]]}, Abs[First[PoincarePeriodicOrbits[doubleSquare[4.5, {a1[t], p1[t]}], {s[[{1, 3}]], 1}]["Orbits"]]["Trace"] - $ds["Trace"]] < 10^-8], True, TestID -> "DoubleSquare-TraceDoesNotDependOnThePlane"];

(* with Sin[a1] every passage through a multiple of Pi is met, and the condition keeps those with Cos[a1] > 0 *)
$fl = PoincareOrbit[flail[0.011], {0., 0.43}, 6000, MaxStepSize -> Infinity];
VerificationTest[{Max[Abs[Sin[$fl["States"][[All, 1]]]]] < 10^-8, Length[$fl["Section"]] > 20, Length[$fl["Times"]] > Length[$fl["Section"]], $fl["EnergyError"] < 10^-10, AllTrue[$fl["Section"][[All, 1]], -Pi <= # < Pi &]}, {True, True, True, True, True}, TestID -> "Flail-SectionAndCondition"];
VerificationTest[Sign[$fl["InitialSectionRate"]], 1, TestID -> "Flail-Direction"];
VerificationTest[With[{r = PoincareAdmissibleRegion[flail[0.011]]}, {r["Status"], r["Range"][[1, 1]] >= -N[Pi], r["Range"][[1, 2]] <= N[Pi], 0 < r["Range"][[2, 1]] < r["Range"][[2, 2]] < 1}], {"BoundedComponents", True, True, True}, TestID -> "Flail-RegionIsRecognisedWithOnePeriod"];

(* above the separatrix the pendulum turns over; the angle stays in one period and the region is bounded *)
VerificationTest[With[{o = PoincareOrbit[pendulumOscillator[1.2], {0., 2.}, 300]}, {MinMax[o["States"][[All, 1]]][[2]] > Pi, AllTrue[o["Section"][[All, 1]], -Pi <= # < Pi &], ListQ[PoincareAdmissibleRegion[pendulumOscillator[1.2]]["Range"]]}], {True, True, True}, TestID -> "Periods-Pendulum"];
(* distances are measured on the cylinder *)
VerificationTest[EChanLopez`PoincareSectionTools`Core`System`wrap[pendulumOscillator[1.2], {{3.1, 1.}} - {{-3.1, 1.}}], {{6.2 - 2 Pi, 0.}}, SameTest -> (Max[Abs[#1 - #2]] < 10^-12 &), TestID -> "Periods-Differences"];

VerificationTest[With[{o = Quiet[PoincareOrbit[curved[-0.4], {0.3, 0.2}, 100]]}, {Max[Abs[o["States"][[All, 1]] - 1]] < 10^-9, AllTrue[o["Section"], (Cos[#[[1]]/3] + Cos[#[[1]]/4]) #[[2]]^2/2 - Cos[#[[1]]] <= -0.4 + 10^-6 &]}], {True, True}, TestID -> "Curved-InsideTheRegion"];

(* the condition selects the lift: with px < 0 the default branch is the backward one *)
backward = hh[1/8, {y[t], py[t]}, "SectionCondition" -> px[t] < 0];
VerificationTest[With[{i = PoincareInitialState[backward, {0.1, 0.05}]}, {i["Status"], i["State"][[2]] < 0, PoincareInitialState[backward, {0.1, 0.05}, "InitialBranch" -> "Forward"]["Status"]}], {"Lifted", True, "NoRootWithCondition"}, TestID -> "Condition-SelectsTheLift"];
VerificationTest[PoincareInitialState[hh[1/8], {0.1, 0.05}]["State"] === PoincareInitialState[hh[1/8], {0.1, 0.05}, "InitialBranch" -> "Forward"]["State"], True, TestID -> "Condition-DefaultIsForward"];
(* the swing-spring is symmetric under x -> -x, which exchanges the two directions *)
VerificationTest[With[{f = PoincareOrbit[swing[0.84, "SectionCondition" -> px[t] > 0], {0.2, 0.3}, 400]["Section"], b = PoincareOrbit[swing[0.84, "SectionCondition" -> px[t] < 0], {0.2, 0.3}, 400]["Section"]}, Max[Abs[Take[f, 50] - Take[b, 50]]] < 10^-8], True, TestID -> "Condition-BranchSymmetry"];

VerificationTest[hh[1/8, {y[t]^2, py[t]}], _Failure, {PoincareSystem::proj}, SameTest -> MatchQ, TestID -> "Projection-NotInvertible"];
VerificationTest[PoincareSystem[{x'[t] == px[t], px'[t] == -x[t], y'[t] == py[t], py'[t] == -y[t]}, (x[t]^2 + px[t]^2 + y[t]^2 + py[t]^2)/2, 1, t, x[t] + y[t], {y[t], py[t]}], _Failure, {PoincareSystem::vars}, SameTest -> MatchQ, TestID -> "Section-TwoVariables"];
VerificationTest[PoincareSystem[{x'[t] == px[t], px'[t] == -x[t], y'[t] == py[t], py'[t] == -y[t]}, (x[t]^2 + px[t]^2 + y[t]^2 + py[t]^2)/2, 1, t, x[t]^2 + 1, {y[t], py[t]}], _Failure, {PoincareSystem::root}, SameTest -> MatchQ, TestID -> "Section-NoRoot"];
VerificationTest[hh[1/8, {y[t], py[t]}, "ProjectionPeriods" -> {-1, None}], _Failure, {PoincareSystem::periods}, SameTest -> MatchQ, TestID -> "Periods-Invalid"];
VerificationTest[PoincareSystem[Normal[doubleSquare[8]]] === doubleSquare[8] && PoincareSystem[Normal[flail[0.011]]] === flail[0.011], True, TestID -> "General-NormalRoundTrip"];

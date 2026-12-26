(* Admissible region, discriminant, diagnostics and induced form *)
Get[FileNameJoin[{DirectoryName[$TestFileName], "Systems.wl"}]];
VerificationTest[With[{r = PoincareAdmissibleRegion[swing[1.74]]}, {r["Components"], Max[Abs[SortBy[r["ComponentBoxes"], #[[1, 1]] &] - {{{-Sqrt[0.87], Sqrt[0.87]}, {-Sqrt[3.48], Sqrt[3.48]}}, {{(3 - Sqrt[0.48])/2, (3 + Sqrt[0.48])/2}, {-Sqrt[0.48], Sqrt[0.48]}}}]] < 0.03}],
  {2, True}, TestID -> "Region-SwingSpringComponents"];
VerificationTest[PoincareAdmissibleRegion[hh[1/8, {px[t], py[t]}]][[{"Status", "Reliability"}]], <|"Status" -> "EveryPoint", "Reliability" -> "Exact"|>, TestID -> "Region-OddDegree"];
convex = With[{g = Sqrt[1 + px[t]^2 + py[t]^2]}, PoincareSystem[{x'[t] == px[t]/g, px'[t] == -x[t], y'[t] == py[t]/g, py'[t] == -y[t] - y[t]^3/20}, g + x[t]^2/2 + y[t]^2/2 + y[t]^4/80, 90, t, y[t], {x[t], px[t]}]];
VerificationTest[With[{r = PoincareAdmissibleRegion[convex]}, {r["FibreClass"], r["Components"], r["UndeterminedFraction"] == 0, Max[Abs[First[r["ComponentBoxes"]] - {{-Sqrt[178], Sqrt[178]}, {-Sqrt[89^2 - 1], Sqrt[89^2 - 1]}}]] < 0.05 Sqrt[89^2 - 1]}],
  {"ConvexCoercive", 1, True, True}, TestID -> "Region-ConvexFibre"];
VerificationTest[Map[PoincareAdmissibleRegion[hh[1/8], #][[{"Status", "Reliability"}]] &, {{0.1, 0.}, {0.5, 0.5}}], {<|"Status" -> "Admissible", "Reliability" -> "Exact"|>, <|"Status" -> "Inadmissible", "Reliability" -> "Exact"|>}, TestID -> "Region-OnePoint"];
(* D9: 1/w changes sign and has no root, so a change of sign does not show that a point is admissible *)
VerificationTest[EChanLopez`PoincareSectionTools`Geometry`AdmissibleRegion`Private`general[1/EChanLopez`PoincareSectionTools`Core`Fibre`W, {-Infinity, Infinity}], -1, TestID -> "D9-PoleIsNotARoot"];
VerificationTest[EChanLopez`PoincareSectionTools`Geometry`AdmissibleRegion`Private`general[Exp[EChanLopez`PoincareSectionTools`Core`Fibre`W] - 2, {-Infinity, Infinity}], 1, TestID -> "D9-RootIsFound"];

(* the discriminant of an interior local maximum of the least energy: the circle r^2 = 2 and the origin *)
VerificationTest[With[{d = PoincareDiscriminant[interior[1], "ProjectionRange" -> {{-2, 2}, {-2, 2}}]}, {Sort[Lookup[d["Components"], "Kind"]], d["SpecialPoints"][[All, {"SingularKind", "Role", "FoldClass"}]], Norm[d["SpecialPoints"][[1, "Point"]]] < 10^-12, d["BoundaryEqualsDiscriminant"]}],
  {{"Curve", "IsolatedPoints"}, {<|"SingularKind" -> "IsolatedPoint", "Role" -> "InteriorIsolatedPoint", "FoldClass" -> "DegenerateBase"|>}, True, False}, TestID -> "Discriminant-InteriorPoint"];
VerificationTest[With[{d = PoincareDiscriminant[hh[1/6], "ProjectionRange" -> {{-1, 2}, {-1, 1}}]}, {d["SpecialPoints"][[All, {"SingularKind", "Role", "FoldClass"}]], d["BoundaryEqualsDiscriminant"]}],
  {{<|"SingularKind" -> "Node", "Role" -> "BoundarySingularPoint", "FoldClass" -> "DegenerateBase"|>}, True}, TestID -> "Discriminant-Saddle"];
VerificationTest[With[{d = PoincareDiscriminant[hh[1/4, {px[t], py[t]}], "ProjectionRange" -> {{-1, 1}, {-1, 1}}]}, {Count[Lookup[d["Components"], "Kind"], "Curve"], Union[Flatten[Map[Keys[#["Roles"]] &, d["Components"]]]], d["BoundaryEqualsDiscriminant"]}],
  {2, {"InteriorDiscriminant"}, False}, TestID -> "Discriminant-InteriorFolds"];
(* convex fibre: the discriminant is the level 1.33 of the minimum over p1, reached at p1 = 0 *)
VerificationTest[With[{d = PoincareDiscriminant[relativistic[1.33], "ProjectionRange" -> {{-1.2, 1.2}, {-1.2, 1.2}}]}, {d["Method"], d["ValidatedPoints"] > 10 && d["UnvalidatedPoints"] == 0, d["BoundaryEqualsDiscriminant"], Max[Map[Abs[Sqrt[1 + #[[2]]^2] + #[[1]]^2/2 + #[[1]]^3/6 - 1.33] &, d["Components"][[1, "Samples"]][[All, "Point"]]]] < 10^-7}],
  {"ConvexMinimum", True, True, True}, TestID -> "Discriminant-ConvexFibre"];
VerificationTest[PoincareDiscriminant[hh[1/8, {px[t], py[t]}]], Failure["autorange", _], {PoincareDiscriminant::autorange}, SameTest -> MatchQ, TestID -> "Discriminant-RangeIsNeeded"];

VerificationTest[With[{f = PoincareReconstructionDiagnostics[hh[1/8], {0.1, 0.}]["Fold"]}, {f["Status"], Max[Abs[f["ObservedHalfSeparations"] - Sqrt[2 f["EnergyGap"]]]] < 10^-12, Abs[f["HalfSeparation"] - Sqrt[2 f["EnergyGap"]]] < 10^-12}], {"Exact", True, True}, TestID -> "Diagnostics-FoldExact"];
(* the chart is singular where the flow is not tangent to the section *)
VerificationTest[PoincareReconstructionDiagnostics[hh[1/8, {px[t], py[t]}, "ReconstructionOptions" -> {"LiftDomain" -> {-Infinity, 1}}], {1/2, 0}]["Phenomena"], {"ChartSingularity", "NearDiscriminant"}, TestID -> "Diagnostics-ChartVersusTangency"];
VerificationTest[{PoincareInducedSymplecticForm[hh[1/8], {0.1, 0.}][[{"Form", "IdentitySign"}]], PoincareInducedSymplecticForm[hh[1/8, {px[t], py[t]}], {0.1, 0.05}, "InitialBranch" -> {"Forward", 2}]["IdentityResidual"] < 10^-10},
  {<|"Form" -> {{0., 1.}, {-1., 0.}}, "IdentitySign" -> 1|>, True}, TestID -> "Form-DensityIdentity"];
VerificationTest[With[{i = PoincareInitialState[hh[1/8], {0.1, 0.}]}, PoincareInducedSymplecticForm[hh[1/8], i["State"]]["Form"]], {{0., 1.}, {-1., 0.}}, TestID -> "Form-OfAState"];
VerificationTest[With[{o = PoincareOrbit[hh[1/8, {px[t], py[t]}], {0.1, 0.05}, 5, "InitialBranch" -> {"Forward", 2}]}, PoincareReconstructionDiagnostics[o]["Status"]], "Lifted", TestID -> "Diagnostics-OrbitKeepsItsBranch"];
VerificationTest[With[{f = PoincareReconstructionDiagnostics[relativistic[1.33], {0.1, 0.2}, "FoldAsymptoticTolerance" -> #]["Fold"]["Status"]}, f] & /@ {10^-6, 10}, {"OutsideAsymptoticRange", "Asymptotic"}, TestID -> "Diagnostics-AsymptoticTolerance"];
(* a quartic minimum is not a fold *)
quartic = PoincareSystem[{x'[t] == 4 px[t]^3, px'[t] == -x[t], y'[t] == py[t], py'[t] == -y[t]}, px[t]^4 + (x[t]^2 + y[t]^2 + py[t]^2)/2, 1, t, x[t], {y[t], py[t]}];
VerificationTest[PoincareReconstructionDiagnostics[quartic, {0, 0}]["Fold"]["Reasons"], {"DegenerateMinimum"}, TestID -> "Diagnostics-DegenerateMinimum"];

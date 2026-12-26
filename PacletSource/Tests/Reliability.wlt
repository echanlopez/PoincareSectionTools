(* Roots of the fibre: what is proved and what is not *)
Get[FileNameJoin[{DirectoryName[$TestFileName], "Systems.wl"}]];
Begin["EChanLopez`PoincareSectionTools`Core`Fibre`"];

(* D1: an enclosure that is not real on a box says nothing about its roots *)
VerificationTest[Lookup[enclosedRoots[Sqrt[W] - 1/2, {-1, 1}, 40], {"Reliability", "Roots"}][[1]], "Undetermined", TestID -> "D1-SqrtOutsideItsDomain"];
VerificationTest[enclosedRoots[Log[W] + 1, {-1, 2}, 40]["Reliability"], "Undetermined", TestID -> "D1-LogOutsideItsDomain"];
VerificationTest[With[{r = enclosedRoots[Sqrt[W] - 1/2, {0, 1}, 40]}, {r["Reliability"], Length[r["Roots"]], Max[Abs[r["Roots"][[All, "Value"]] - 1/4]] < 10^-15}], {"IntervalEnclosure", 1, True}, TestID -> "D1-SqrtOnItsDomain"];
VerificationTest[With[{r = enclosedRoots[Log[W] + 1, {1/10, 2}, 40]}, {r["Reliability"], Max[Abs[r["Roots"][[All, "Value"]] - Exp[-1.]]] < 10^-15}], {"IntervalEnclosure", True}, TestID -> "D1-LogOnItsDomain"];
VerificationTest[Lookup[enclosedRoots[Exp[W] + 1, {-5, 5}, 40], {"Reliability", "Roots"}], {"IntervalEnclosure", {}}, TestID -> "D1-ProvedAbsence"];
VerificationTest[enclosedRoots[BesselJ[0, W] + 2, {-5, 5}, 6]["Reliability"], "Undetermined", TestID -> "D1-FunctionOutsideTheList"];
VerificationTest[enclosedRoots[Tan[W] - 1/2, {0, 3}, 40]["Reliability"], "Undetermined", TestID -> "D1-Pole"];
VerificationTest[enclosedRoots[(Exp[W] - 1)^2, {-1, 2}, 40]["Reliability"], "Undetermined", TestID -> "D1-DoubleRootIsNotProved"];
VerificationTest[With[{r = enclosedRoots[Sin[W] - W/10, {-20, 20}, 40]}, {r["Reliability"], Length[r["Roots"]], Max[Abs[Sin[#] - #/10 & /@ r["Roots"][[All, "Value"]]]] < 10^-14}], {"IntervalEnclosure", 7, True}, TestID -> "D1-SeveralRoots"];
(* the root 1/2 is at the middle of the domain *)
VerificationTest[Lookup[enclosedRoots[Exp[W] - Exp[1/2], {0, 1}, 40], "Reliability"], "IntervalEnclosure", TestID -> "D1-RootAtTheMiddle"];
(* the values of a function lie inside its enclosure *)
VerificationTest[BlockRandom[SeedRandom[7]; AllTrue[{Sqrt[W + 3] Exp[-W], Log[W^2 + 1] - W, Sin[3 W] Cosh[W], Abs[W - 1/3] W, ArcTan[W]/(2 + Tanh[W]), (W + 4)^(3/2)}, Function[f,
     AllTrue[Range[40], Module[{a, b, e, v}, {a, b} = Sort[RandomReal[{-2.9, 3}, 2]]; e = enclosure[f, Interval[{a, b}]]; v = N[f /. W -> #] & /@ RandomReal[{a, b}, 20]; e =!= $Failed && AllTrue[v, IntervalMemberQ[e, #] &]] &]]]], True, TestID -> "D1-EnclosuresContainTheValues"];

(* D5: strictly convex fibres *)
rel[c_] := Sqrt[1 + W^2] - c;
VerificationTest[With[{r = convexRoots[rel[2]]}, {r["Reliability"], Max[Abs[r["Roots"][[All, "Value"]] - {-Sqrt[3.], Sqrt[3.]}]] < 10^-14}], {"IntervalEnclosure", True}, TestID -> "D5-TwoRoots"];
VerificationTest[Lookup[convexRoots[rel[1/2]], {"Reliability", "Roots"}], {"IntervalEnclosure", {}}, TestID -> "D5-NoRoots"];
VerificationTest[Lookup[convexRoots[rel[1 - 10^-9]], {"Reliability", "Roots"}], {"IntervalEnclosure", {}}, TestID -> "D5-NoRootsNearTheFold"];
VerificationTest[With[{r = convexRoots[rel[1 - 10^-17]]}, {r["Reliability"], Length[r["Roots"]]}], {"NumericallyValidated", 1}, TestID -> "D5-OnTheFold"];
VerificationTest[With[{r = convexRoots[rel[1]]}, {r["Reliability"], r["Roots"][[All, "Multiplicity"]]}], {"NumericallyValidated", {2}}, TestID -> "D5-DoubleRoot"];

(* a point outside the list of proofs is only estimated; the exponential fibre has a positive second derivative but no minimum *)
VerificationTest[estimatedRoots[Exp[W] - 2, {-Infinity, Infinity}][[{"Reliability", "Method"}]], <|"Reliability" -> "Estimated", "Method" -> "NumericalSearch"|>, TestID -> "Estimated-Search"];
End[];

exponential = PoincareSystem[{x'[t] == Exp[px[t]], px'[t] == -x[t], y'[t] == py[t], py'[t] == -y[t]}, Exp[px[t]] + (x[t]^2 + y[t]^2 + py[t]^2)/2, 1, t, x[t], {y[t], py[t]}];
VerificationTest[{EChanLopez`PoincareSectionTools`Core`Fibre`fibreModel[exponential]["Class"], PoincareInitialState[exponential, {0.1, 0.2}][[{"Status", "Reliability"}]]}, {"General", <|"Status" -> "Lifted", "Reliability" -> "Estimated"|>}, TestID -> "Convexity-WithoutCoercivityIsNotUsed"];
VerificationTest[PoincareInitialState[exponential, {0.1, 0.2}, "ReconstructionOptions" -> {"RequireCertifiedUniqueness" -> True}]["Status"], "UncertifiedUniqueness", TestID -> "RequireCertifiedUniqueness"];
VerificationTest[PoincareInitialState[exponential, {2, 0}]["Status"], "NoRootFound", TestID -> "Estimated-NoClaimOfAbsence"];
(* the quartic fibre is strictly convex, but its critical point is degenerate: there are two simple roots inside the region *)
quartic = PoincareSystem[{x'[t] == 4 px[t]^3, px'[t] == -x[t], y'[t] == py[t], py'[t] == -y[t]}, px[t]^4 + (x[t]^2 + y[t]^2 + py[t]^2)/2, 1, t, x[t], {y[t], py[t]}];
VerificationTest[With[{i = PoincareInitialState[quartic, {0, 0}]}, {i["Reliability"], i["Roots"]}], {"Exact", {-1., 1.}}, TestID -> "Quartic-Roots"];
VerificationTest[Table[PoincareInitialState[toda["ReconstructionOptions" -> o], {0.5, 0.3}][[{"RootReliability", "RootMethod"}]], {o, {{}, {"LiftDomain" -> {-3, 3}}}}],
  {<|"RootReliability" -> "IntervalEnclosure", "RootMethod" -> "Convexity"|>, <|"RootReliability" -> "IntervalEnclosure", "RootMethod" -> "IntervalBisection"|>}, TestID -> "Toda-TwoMethods"];
VerificationTest[With[{i = PoincareInitialState[relativistic[1.33], {0.1, 0.2}]}, {i["Status"], i["RootReliability"], i["RootMethod"], Abs[Total[i["Roots"]]] < 10^-10}], {"Lifted", "IntervalEnclosure", "Convexity", True}, TestID -> "Relativistic-ConvexFibre"];
VerificationTest[With[{s = swing[0.84]}, {EChanLopez`PoincareSectionTools`Core`Fibre`fibreModel[s]["Class"], PoincareInitialState[s, {0.1, 0.2}]["Reliability"]}], {"CoerciveQuadratic", "Exact"}, TestID -> "SwingSpring-Exact"];

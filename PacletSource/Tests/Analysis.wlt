(* Recurrence, box counting, continuation and revalidation *)
Get[FileNameJoin[{DirectoryName[$TestFileName], "Systems.wl"}]];
$osc = PoincareOrbit[osc[Sqrt[2]], {0.3, 0.2}, 300];
VerificationTest[With[{r = PoincareRotationNumber[$osc]}, {Abs[r["RotationNumber"] + Sqrt[2] - 1] < 0.005, r["Monotone"], r["CenterSource"]}], {True, True, "Centroid"}, TestID -> "Rotation-Centroid"];
(* around the true centre the mean rotation converges as 1/N *)
VerificationTest[Abs[PoincareRotationNumber[$osc, {0, 0}]["RotationNumber"] + Sqrt[2] - 1] < 0.002, True, TestID -> "Rotation-GivenCentre"];
VerificationTest[With[{p = $osc["ReturnMapPoints"], r = PoincareRecurrenceStatistics[$osc, "RecurrenceRadius" -> 0.1, "ProjectionRange" -> {{-1, 1}, {-1.5, 1.5}}]},
   {r["Radius"], r["RecurrenceRate"] == Count[Flatten[Table[Norm[p[[i]] - p[[j]]], {i, Length[p]}, {j, i + 1, Length[p]}]], _?(# <= 0.3 &)]/Binomial[Length[p], 2]}], {0.3, True}, SameTest -> (Abs[#1[[1]] - #2[[1]]] < 10^-12 && #1[[2]] === #2[[2]] &), TestID -> "Recurrence-DirectCount"];
VerificationTest[With[{p = $osc["ReturnMapPoints"]}, PoincareRecurrenceStatistics[$osc, "RecurrenceRadius" -> 0.1, "TheilerWindow" -> 5, "ProjectionRange" -> {{-1, 1}, {-1.5, 1.5}}]["RecurrenceRate"] ==
    Mean[Flatten[Table[Boole[Norm[p[[i]] - p[[j]]] <= 0.3], {i, Length[p]}, {j, i + 6, Length[p]}]]]], True, TestID -> "Recurrence-TheilerWindow"];

(* D3: the fraction of boxes visited by n uniform points among m boxes is 1 - Exp[-n/m], whatever the shape of the window *)
VerificationTest[BlockRandom[SeedRandom[11]; Table[Module[{p = Transpose[{RandomReal[{0, a}, 6000], RandomReal[{0, 1}, 6000]}], f, m},
      f = EChanLopez`PoincareSectionTools`Analysis`Recurrence`fillFraction[p, N[{{0, a}, {0, 1}}], 6, True &]; m = 4^6/a; {f["RegionBoxes"] == m, Abs[f["FillFraction"] - (1 - Exp[-6000./m])] < 0.03}], {a, {1, 2, 4}}]], ConstantArray[{True, True}, 3], TestID -> "D3-FillFractionOfUniformPoints"];
VerificationTest[With[{f = PoincareFillFraction[PoincareOrbit[hh[1/8], {-0.25, 0.}, 3000]]}, {f["Status"], 0 < f["FillFraction"] < 1}], {"Computed", True}, TestID -> "D3-FillFractionOfAnOrbit"];
VerificationTest[With[{d = PoincareBoxCountingDimension[PoincareOrbit[osc[Sqrt[2]], {0.3, 0.2}, 3000]]}, {Abs[d["Dimension"] - 1] < 0.25, d["Reliability"]}], {True, "Undetermined"}, TestID -> "Dimension-InvariantCurve"];
VerificationTest[PoincareBoxCountingDimension[orbit1]["Status"], "TooFewPoints", TestID -> "Dimension-TooFewPoints"];

$po = First[PoincarePeriodicOrbits[hh[0.1073], {{0.3, 0.}, 1}]["Orbits"]];
VerificationTest[With[{c = PoincareEnergyContinuation[$po, Subdivide[0.06, 0.16, 20]]}, {c["Status"], Lookup[c["CriticalPoints"], "Kind"], Max[Abs[Lookup[c["CriticalPoints"], "Energy"] - {0.10243, 0.12722, 0.14865}]] < 10^-4, Max[Abs[Lookup[c["CriticalPoints"], "TraceResidual"]]] < 10^-8, Length[c["Energies"]]}],
  {"Completed", {"Resonance1:4", "Resonance1:3", "Multiplier-1"}, True, True, 22}, TestID -> "Continuation-HenonHeiles"];
VerificationTest[PoincareEnergyContinuation[$po, {0.1073}], _Failure, {PoincareEnergyContinuation::energies}, SameTest -> MatchQ, TestID -> "Continuation-NoNewEnergies"];

$o = PoincareOrbit[hh[1/8], {0.1, 0.}, 100];
VerificationTest[Map[PoincareOrbitRevalidation[$o, "RevalidationMode" -> #]["Verdict"] &, {"ToleranceRefinement", "Symplectic"}], {"Stable", "Stable"}, TestID -> "Revalidation-Stable"];
VerificationTest[PoincareOrbitRevalidation[PoincareOrbit[interior[1], {0.5, 0.}, 20], "RevalidationMode" -> "Symplectic"][[{"Status", "Verdict"}]], <|"Status" -> "NotSeparable", "Verdict" -> "Inconclusive"|>, TestID -> "Revalidation-NotSeparable"];
(* D2: an extended orbit is compared over its whole length *)
VerificationTest[With[{r = PoincareOrbitRevalidation[ExtendPoincareOrbit[$o, 200], "RevalidationDigits" -> 2]}, {r["Verdict"], r["Orbit"]["FinalTime"], r["ReturnsCompared"] == r["ReturnsStayingClose"] > 40}], {"Stable", 300., True}, SameTest -> (#1[[1]] === #2[[1]] && Abs[#1[[2]] - #2[[2]]] < 10^-9 && #1[[3]] === #2[[3]] &), TestID -> "D2-RevalidationAfterExtension"];
VerificationTest[Keys[PoincareOrbitRevalidation[$o, "RevalidationMode" -> "Symplectic"]] === Keys[PoincareOrbitRevalidation[$o, "RevalidationDigits" -> 1]], True, TestID -> "Revalidation-SameStructure"];

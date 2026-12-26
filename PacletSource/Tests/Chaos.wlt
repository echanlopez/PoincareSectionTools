(* Chaos indicators *)
Get[FileNameJoin[{DirectoryName[$TestFileName], "Systems.wl"}]];
count := EChanLopez`PoincareSectionTools`Core`Integration`$integrationCount;
$orbits = PoincareOrbits[hh[1/8], {{-0.25, 0.}, {0.1, 0.}}, 1000];
{$chaotic, $regular} = PoincareChaosIndicators[$orbits];
(* for a chaotic orbit the mean MEGNO grows as lambda t/2 *)
VerificationTest[{$chaotic["Classification"], $chaotic["SALI"]["Value"] < 10^-8, Abs[2 $chaotic["MEGNO"]["Value"]/$chaotic["Time"] - $chaotic["LyapunovExponent"]["Value"]] < 0.01, $regular["Classification"], Abs[$regular["MEGNO"]["Value"] - 2] < 0.3},
  {"Chaotic", True, True, "Regular", True}, TestID -> "Indicators-HenonHeiles"];
(* deviations of a linear isochronous system do not grow *)
VerificationTest[With[{r = PoincareChaosIndicators[PoincareOrbit[osc[1], {0.3, 0.2}, 200]]}, {Abs[r["LyapunovExponent"]["Value"]] < 10^-8, Abs[r["SALI"]["Value"] - Sqrt[2]] < 10^-6, Abs[r["GALI"][4]["Value"] - 1] < 10^-6}], {True, True, True}, TestID -> "Indicators-LinearOscillator"];
VerificationTest[Map[#["Value"] &, {PoincareLyapunovExponent[$chaotic], PoincareMEGNO[$chaotic], PoincareSALI[$chaotic], PoincareGALI[$chaotic, 3]}] === {$chaotic["LyapunovExponent"]["Value"], $chaotic["MEGNO"]["Value"], $chaotic["SALI"]["Value"], $chaotic["GALI"][3]["Value"]}, True, TestID -> "Indicators-SingleValues"];
VerificationTest[Module[{n = count}, {PoincareLyapunovExponent[$regular], PoincareMEGNO[$regular], PoincareSALI[$regular], PoincareGALI[$regular, 2]}; count - n], 0, TestID -> "Indicators-ReuseDoesNotIntegrate"];
orbit1;
VerificationTest[Module[{n = count}, PoincareChaosIndicators[orbit1]; count - n], 1, TestID -> "Indicators-OneIntegration"];
VerificationTest[Intersection[Keys[PoincareChaosIndicators[orbit1, {"SALI"}]], {"SALI", "GALI", "MEGNO", "LyapunovExponent"}], {"SALI"}, TestID -> "Indicators-Subset"];
VerificationTest[PoincareSALI[orbit1]["Value"] === PoincareChaosIndicators[orbit1]["SALI"]["Value"], True, TestID -> "Indicators-DirectCall"];
(* D7 *)
VerificationTest[With[{a = PoincareChaosIndicators[orbit1, "IndicatorTime" -> 20, WorkingPrecision -> 30, "IndicatorPrecisionGoal" -> 18], b = PoincareChaosIndicators[orbit1, "IndicatorTime" -> 20]}, {a["EnergyError"] < 10^-12, Abs[a["SALI"]["Value"] - b["SALI"]["Value"]] < 10^-6, a["EnergyError"] < b["EnergyError"]}], {True, True, True}, TestID -> "D7-WorkingPrecisionInIndicators"];
VerificationTest[PoincareChaosIndicators[orbit1, "ClassificationThresholds" -> <|"MEGNO" -> {0, 0.01}|>, "IndicatorTime" -> 50]["Classification"], "Chaotic", TestID -> "Indicators-Thresholds"];
VerificationTest[PoincareChaosIndicators[orbit1, "ClassificationThresholds" -> 3], _Failure, {PoincareChaosIndicators::opt}, SameTest -> MatchQ, TestID -> "Indicators-InvalidThresholds"];
VerificationTest[PoincareGALI[orbit1, 5], _Failure, {PoincareGALI::order}, SameTest -> MatchQ, TestID -> "GALI-InvalidOrder"];
VerificationTest[PoincareChaosIndicators[orbit1, {"FLI"}], _Failure, {PoincareChaosIndicators::ind}, SameTest -> MatchQ, TestID -> "Indicators-Unknown"];
VerificationTest[PoincareMEGNO[hh[1/8], orbit1], Failure["IncompatibleEnergy", _], {PoincareMEGNO::IncompatibleEnergy}, SameTest -> MatchQ, TestID -> "Indicators-IncompatibleSystem"];

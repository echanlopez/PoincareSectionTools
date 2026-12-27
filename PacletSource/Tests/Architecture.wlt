(* Public symbols, contexts and direction of the dependencies *)
Get[FileNameJoin[{DirectoryName[$TestFileName], "Systems.wl"}]];
VerificationTest[Names["EChanLopez`PoincareSectionTools`*"], Sort[{"ClickPoincarePlot2D", "ExtendPoincareOrbit", "PoincareAdmissibleRegion", "PoincareBoxCountingDimension", "PoincareChaosIndicators", "PoincareChaosPlot", "PoincareDiscriminant", "PoincareDiscriminantPlot", "PoincareEnergyContinuation", "PoincareEnergyContinuationPlot", "PoincareFillFraction", "PoincareGALI", "PoincareInducedSymplecticForm", "PoincareInitialState", "PoincareLyapunovExponent", "PoincareMEGNO", "PoincareMonodromyMatrix", "PoincareMonodromyValidation", "PoincareOrbit", "PoincareOrbitData", "PoincareOrbitReport", "PoincareOrbitRevalidation", "PoincareOrbits", "PoincarePeriodicOrbitCandidates", "PoincarePeriodicOrbitStability", "PoincarePeriodicOrbits", "PoincareProject", "PoincareProjectOpen", "PoincareProjectSave", "PoincareReconstructionDiagnostics", "PoincareRecurrenceStatistics", "PoincareReturnMap", "PoincareReturnMapPlot", "PoincareRotationNumber", "PoincareSALI", "PoincareSectionPlot", "PoincareSystem"}], TestID -> "Architecture-PublicSymbols"];
VerificationTest[Select[$ContextPath, StringStartsQ[#, "EChanLopez`"] && # =!= "EChanLopez`PoincareSectionToolsTests`" &], {"EChanLopez`PoincareSectionTools`"}, TestID -> "Architecture-ContextPath"];
VerificationTest[AllTrue[Names["EChanLopez`PoincareSectionTools`*"], StringQ[ToExpression[# <> "::usage"]] &], True, TestID -> "Architecture-Usage"];

(* a module only uses modules that are loaded before it *)
$order = {"Utilities", "Core`System", "Core`Fibre", "Core`Reconstruction", "Core`Integration", "Core`OrbitData", "Geometry`AdmissibleRegion", "Geometry`Discriminant", "Geometry`Diagnostics",
   "PeriodicOrbits`Stability", "PeriodicOrbits`Candidates", "PeriodicOrbits`Monodromy", "Chaos`Indicators", "Analysis`Recurrence", "Analysis`Continuation", "Analysis`Revalidation",
   "Persistence`Format", "Persistence`Journal", "Persistence`Project", "Visualization`Plots", "Visualization`OrbitReport", "Interface`Store", "Interface`Panel", "Interface`Session"};
$root = "EChanLopez`PoincareSectionTools`";
module["Global`"] = Infinity;
module[c_String] := FirstCase[MapIndexed[{#1, First[#2]} &, $order], {m_, i_} /; StringStartsQ[c, $root <> m <> "`"] :> i, 0];
uses[name_String] := With[{h = ToExpression[name, InputForm, Hold]}, Union[Cases[Map[#[h[[1]]] &, {Function[s, {}, HoldAll]}], _, {0}],
    Cases[Join @@ (Function[f, Function[s, Hold[Evaluate[f[s]]], HoldAll] @@ h] /@ {OwnValues, DownValues, SubValues, UpValues}), s_Symbol :> With[{c = Context[Unevaluated[s]]}, c /; StringStartsQ[c, $root | "Global`"]], {0, Infinity}, Heads -> True]]];
VerificationTest[Flatten[Table[Module[{names = Names[$root <> m <> "`*"] ~Join~ Names[$root <> m <> "`Private`*"], i = First[FirstPosition[$order, m]]},
     Select[names, Function[n, AnyTrue[Select[uses[n], StringQ], module[#] > i &]]]], {m, $order}]], {}, TestID -> "Architecture-Dependencies"];
(* the search of the previous test does find dependencies *)
VerificationTest[SubsetQ[uses[$root <> "Core`OrbitData`Private`newOrbit"], {$root <> "Core`Integration`", $root <> "Core`Reconstruction`"}], True, TestID -> "Architecture-DependenciesAreDetected"];

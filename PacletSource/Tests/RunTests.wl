(* Runs the tests of the paclet in a clean kernel:
     wolfram -script RunTests.wl                all files
     wolfram -script RunTests.wl Core.wlt       some of them *)
Begin["EChanLopez`PoincareSectionToolsRun`"];
$here = DirectoryName[$InputFileName];
Get[FileNameJoin[{ParentDirectory[$here], "Kernel", "PoincareSectionTools.wl"}]];
short[e_] := StringTake[ToString[e, InputForm], UpTo[700]];
Do[With[{r = TestReport[f, ProgressReporting -> False]}, {bad = Select[Values[r["TestResults"]], #["Outcome"] =!= "Success" &]},
    Print[FileNameTake[f], ": ", r["TestsSucceededCount"], " passed, ", Length[bad], " failed"];
    Scan[Print["  ", #["TestID"], " (", #["Outcome"], ")\n    expected  ", short[#["ExpectedOutput"]], "\n    actual    ", short[#["ActualOutput"]], "\n    messages  ", short[#["ActualMessages"]]] &, bad]],
  {f, With[{chosen = Select[$CommandLine, StringEndsQ[".wlt"]]}, If[chosen =!= {}, Map[FileNameJoin[{$here, #}] &, chosen], FileNames["*.wlt", $here]]]}];
End[];

(* Projects: history, saving, recovery and safety. An orbit is never integrated again to open a project. *)
Get[FileNameJoin[{DirectoryName[$TestFileName], "Systems.wl"}]];
count := EChanLopez`PoincareSectionTools`Core`Integration`$integrationCount;
op = EChanLopez`PoincareSectionTools`Persistence`Project`operate;
$dir = CreateDirectory[];
loc[n_] := FileNameJoin[{$dir, n <> ".pst"}];
close = EChanLopez`PoincareSectionTools`Persistence`Project`closeProject;
$orbits = PoincareOrbits[hh[1/8], Table[{0.02 k, 0.01 k}, {k, 1, 20}], 40];
$one = PoincareOrbit[hh[1/8], {-0.1, 0.05}, 40];
files[l_, p_] := ReverseSort[FileNames[p, l]];
damage[f_, pos_] := Module[{b = Normal[ReadByteArray[f]]}, b[[pos]] = Mod[b[[pos]] + 1, 256]; DeleteFile[f]; With[{s = OpenWrite[f, BinaryFormat -> True]}, BinaryWrite[s, b]; Close[s]]];
cut[f_, n_] := Module[{b = Normal[ReadByteArray[f]]}, DeleteFile[f]; With[{s = OpenWrite[f, BinaryFormat -> True]}, BinaryWrite[s, Drop[b, -n]]; Close[s]]];

(* ---- history ---- *)
$p = PoincareProject[hh[1/8], $orbits, "Name" -> "HenonHeiles"];
ids = Map[#["ID"] &, $orbits];
VerificationTest[$p["Orbits"] === $orbits, True, TestID -> "Project-Orbits"];
VerificationTest[Module[{a = op[$p, "Add", $one], b, c}, b = op[a, "Undo"]; c = op[b, "Redo"]; {Length[a["Orbits"]], b["Orbits"] === $orbits, c["Orbits"] === a["Orbits"]}], {21, True, True}, TestID -> "History-UndoRedo"];
VerificationTest[Module[{a = op[$p, "Delete", ids[[{2, 5}]]], e}, e = op[a, "Extend", ExtendPoincareOrbit[$orbits[[1]], 10]]; {Length[a["Orbits"]], e["Orbits"][[1]]["Revision"], op[e, "Undo"]["Orbits"][[1]]["Revision"], op[op[e, "Undo"], "Undo"]["Orbits"] === $orbits}], {18, 2, 1, True}, TestID -> "History-DeleteAndExtend"];
VerificationTest[Module[{a = op[op[$p, "Undo"], "Add", $one]}, op[a, "Redo"] === a], True, TestID -> "History-ANewOperationClearsRedo"];

(* ---- test A: 20 orbits come back identical and nothing is integrated ---- *)
$saved = PoincareProjectSave[$p, loc["A"]]; close[$saved];
VerificationTest[Module[{n = count, q = PoincareProjectOpen[loc["A"]]}, {q["Orbits"] === $orbits, count - n, q["Name"], q["Problems"], q["System"] === hh[1/8]}], {True, 0, "HenonHeiles", {}, True}, TestID -> "A-OrbitsAreIdentical"];
(* ---- test B: the history survives, and it continues ---- *)
VerificationTest[Module[{q = PoincareProjectOpen[loc["A"]], a, r}, a = op[q, "Add", $one]; a = op[a, "Undo"]; (* the kernel ends here without saving *) r = PoincareProjectOpen[loc["A"]];
    {Length[a["Orbits"]], Length[r["Orbits"]], Length[op[r, "Redo"]["Orbits"]], op[r, "Redo"]["Orbits"][[-1]] === $one}], {20, 20, 21, True}, TestID -> "B-HistoryWithoutSaving"];

(* ---- test D: an interruption leaves the previous state or the new one ---- *)
prepare[n_] := Module[{q = PoincareProjectSave[PoincareProject[hh[1/8], Take[$orbits, 5], "Name" -> n], loc[n]]}, q = op[q, "Add", $orbits[[6]]]; op[q, "Add", $orbits[[7]]]];
VerificationTest[prepare["D1"]; cut[First[files[loc["D1"], "journal-*.bin"]], 17]; Module[{q = PoincareProjectOpen[loc["D1"]]}, {q["Orbits"] === Take[$orbits, 6], q["Problems"][[1]]["Problem"], op[q, "Add", $orbits[[8]]]["Orbits"] === $orbits[[{1, 2, 3, 4, 5, 6, 8}]]}],
  {True, "IncompleteJournal", True}, {PoincareProjectOpen::recovered}, TestID -> "D-JournalCut"];
VerificationTest[Length[PoincareProjectOpen[loc["D1"]]["Orbits"]], 7, TestID -> "D-WorkContinuesAfterRecovery"];
VerificationTest[prepare["D2"]; Export[FileNameJoin[{loc["D2"], "orbits", "loose.wxf.1.tmp"}], "x", "Text"]; PoincareProjectOpen[loc["D2"]]["Orbits"] === Take[$orbits, 7], True, TestID -> "D-TemporaryFileIsIgnored"];
VerificationTest[prepare["D3"]; damage[First[files[loc["D3"], "manifest-*.wxf"]], 400]; Module[{r = PoincareProjectOpen[loc["D3"]]}, MatchQ[r, Failure["Damaged", _]]], True, {PoincareProjectOpen::Damaged}, TestID -> "D-OnlyIndexDamaged"];
VerificationTest[Module[{q = prepare["D4"]}, PoincareProjectSave[q]; damage[First[files[loc["D4"], "manifest-*.wxf"]], 400]; q = PoincareProjectOpen[loc["D4"]]; {q["Orbits"] === Take[$orbits, 7], q["Problems"][[1]]["Problem"]}], {True, "DamagedIndex"}, {PoincareProjectOpen::recovered}, TestID -> "D-PreviousIndexIsUsed"];
VerificationTest[prepare["D5"]; damage[FileNameJoin[{loc["D5"], "orbits", ids[[3]] <> ".r1.wxf"}], 900]; DeleteFile[FileNameJoin[{loc["D5"], "orbits", ids[[4]] <> ".r1.wxf"}]];
   Module[{q = PoincareProjectOpen[loc["D5"]]}, {q["Orbits"] === $orbits[[{1, 2, 5, 6, 7}]], Sort[Lookup[q["Problems"], "Problem"]], Sort[Lookup[q["Problems"], "Point"]] === Sort[Map[#["ProjectionPoint"] &, $orbits[[{3, 4}]]]]}], {True, {"DamagedOrbit", "MissingOrbit"}, True}, {PoincareProjectOpen::recovered}, TestID -> "D-DamagedOrbitsDoNotStopTheOthers"];

(* ---- test E: formats ---- *)
VerificationTest[Module[{f = "EChanLopez`PoincareSectionTools`Persistence`Format`", new}, CreateDirectory[loc["E"]];
   new = BinarySerialize[<|"Format" -> "PoincareSectionTools/Manifest", "FormatVersion" -> {99, 0}, "Checksum" -> "", "Payload" -> ByteArray[{1}]|>];
   With[{s = OpenWrite[FileNameJoin[{loc["E"], "manifest-000001.wxf"}], BinaryFormat -> True]}, BinaryWrite[s, new]; Close[s]]; {PoincareProjectOpen[loc["E"]][[1]], Length[FileNames["*", loc["E"]]]}], {"NewerFormat", 1}, {PoincareProjectOpen::NewerFormat}, TestID -> "E-NewerFormatIsNotTouched"];
VerificationTest[Block[{EChanLopez`PoincareSectionTools`Persistence`Format`$FormatVersion = {3, 0}, EChanLopez`PoincareSectionTools`Persistence`Format`$migrations = <|{"X", 1} -> (Append[#, 2] &), {"X", 2} -> (Append[#, 3] &)|>},
   {EChanLopez`PoincareSectionTools`Persistence`Format`migrate["X", {1, 0}, {1}], EChanLopez`PoincareSectionTools`Persistence`Format`migrate["Y", {1, 0}, {1}]}], {{1, 2, 3}, "OldFormat"}, TestID -> "E-MigrationsAreChained"];

(* ---- test H: a copied folder opens ---- *)
VerificationTest[CopyDirectory[loc["A"], loc["H"]]; PoincareProjectOpen[loc["H"]]["Orbits"][[1 ;; 20]] === $orbits, True, TestID -> "H-CopiedFolder"];
VerificationTest[Module[{f = FileNameJoin[{$dir, "one.pst.wxf"}], q}, PoincareProjectSave[$p, f]; PoincareProjectSave[$p, f]; q = PoincareProjectOpen[f]; {q["Orbits"] === $orbits, q["History"] === $p["History"], FileByteCount[f] < 10^6}], {True, True, True}, TestID -> "Archive-RoundTrip"];

(* ---- safety: a file cannot run code ---- *)
VerificationTest[Module[{f = "EChanLopez`PoincareSectionTools`Persistence`Format`", b, r}, b = BinarySerialize[Unevaluated[<|"a" -> Global`attack[1]|>]]; r = BinarySerialize[<|"Format" -> "PoincareSectionTools/View", "FormatVersion" -> {1, 0}, "Checksum" -> Hash[b, "SHA256", "HexString"], "Payload" -> b|>];
   EChanLopez`PoincareSectionTools`Persistence`Format`decode["View", r]], "Unsafe", TestID -> "Safety-UnknownSymbol"];
VerificationTest[Map[EChanLopez`PoincareSectionTools`Persistence`Format`safeQ, {HoldComplete[Run["x"]], HoldComplete[Sin[\[FormalZ][1]] + Sqrt[2]], HoldComplete[Get["x"]], HoldComplete[<|"a" -> {1., 2.}|>], HoldComplete[ToExpression["1"]]}], {False, True, False, True, False}, TestID -> "Safety-ListOfFunctions"];
VerificationTest[Module[{s = PoincareSystem[Append[KeyDrop[Normal[hh[1/8]], {}], "Time" -> "t"]]}, Module[{q = PoincareProjectSave[PoincareProject[doubleSquare[4.5], {PoincareOrbit[doubleSquare[4.5], {34.894, 18.006}, 20]}], loc["DS"]]}, PoincareProjectOpen[loc["DS"]]["Orbits"] === q["Orbits"]]], True, TestID -> "Safety-GeneralSystemsAreAccepted"];

(* ---- results and other operations ---- *)
VerificationTest[Module[{set = EChanLopez`PoincareSectionTools`Persistence`Project`setResult, get = EChanLopez`PoincareSectionTools`Persistence`Project`getResult, r, q, po},
   r = PoincareRotationNumber[$orbits[[1]]]; po = PoincarePeriodicOrbits[$orbits[[15]]]; q = PoincareProjectSave[PoincareProject[hh[1/8], $orbits], loc["R"]]; q = set[set[q, $orbits[[1]], "PoincareRotationNumber", r], $orbits[[15]], "PoincarePeriodicOrbits", po];
   q = PoincareProjectOpen[loc["R"]]; {get[q, $orbits[[1]], "PoincareRotationNumber"] === r, get[q, $orbits[[15]], "PoincarePeriodicOrbits"]["Orbits"] === po["Orbits"], get[q, $orbits[[2]], "PoincareRotationNumber"]}], {True, True, Missing["NotComputed"]}, TestID -> "Results-AreStored"];
VerificationTest[Module[{q = PoincareProjectSave[PoincareProject[hh[1/8], $orbits], loc["C"]]}, q = op[q, "Delete", ids[[;; 15]]]; q = EChanLopez`PoincareSectionTools`Persistence`Project`compactProject[q]; {Length[FileNames["*.wxf", FileNameJoin[{loc["C"], "orbits"}]]], PoincareProjectOpen[loc["C"]]["Orbits"] === $orbits[[16 ;;]]}], {5, True}, TestID -> "Compact"];
VerificationTest[Module[{q = PoincareProjectSave[PoincareProject[hh[1/8]], loc["K"]]}, Do[q = op[q, "Add", $one]; q = op[q, "Undo"], {80}]; {Length[files[loc["K"], "manifest-*.wxf"]] <= 3, PoincareProjectOpen[loc["K"]]["Orbits"]}], {True, {}}, TestID -> "Checkpoints-KeepThreeIndexes"];
VerificationTest[PoincareProjectOpen[loc["nothing"]], Failure["NoProject", _], {PoincareProjectOpen::NoProject}, SameTest -> MatchQ, TestID -> "Open-NoProject"];
VerificationTest[PoincareProject[hh[1/9], $orbits], Failure["IncompatibleEnergy", _], {PoincareProject::IncompatibleEnergy}, SameTest -> MatchQ, TestID -> "Project-IncompatibleOrbits"];
VerificationTest[PoincareProjectSave[$p, loc["R"]], Failure["exists", _], {PoincareProjectSave::exists}, SameTest -> MatchQ, TestID -> "Save-DoesNotReplaceAnotherProject"];
(* a project in use by another process is opened only to read *)
VerificationTest[Module[{f = FileNameJoin[{loc["A"], "lock.wxf"}], q}, DeleteFile[f]; EChanLopez`PoincareSectionTools`Persistence`Format`writeFile[f, "Lock", <|"Machine" -> "another", "Process" -> 1|>]; q = PoincareProjectOpen[loc["A"]]; {q["Access"], Length[op[q, "Add", PoincareOrbit[hh[1/8], {-0.1, 0.06}, 10]]["Orbits"]]}], {"Read", 22}, {PoincareProjectOpen::ReadOnly}, TestID -> "Lock-ReadOnly"];

(* ---- test F: limits of time and size ---- *)
VerificationTest[Module[{o = PoincareOrbit[hh[1/8], {0.1, 0.05}, 1000], os, q, ts, to}, os = Table[PoincareOrbitData[Append[Normal[o], "ID" -> CreateUUID[]]], {200}]; ts = First[AbsoluteTiming[q = PoincareProjectSave[PoincareProject[hh[1/8], os], loc["F"]]]]; close[q]; to = First[AbsoluteTiming[q = PoincareProjectOpen[loc["F"]]]];
   $timesF = {ts, to, FileByteCount[First[FileNames["*.wxf", FileNameJoin[{loc["F"], "orbits"}]]]]}; {Length[q["Orbits"]], ts < 20, to < 4, Last[$timesF] < 25000}], {200, True, True, True}, TestID -> "F-200Orbits"];
Quiet[DeleteDirectory[$dir, DeleteContents -> True]];

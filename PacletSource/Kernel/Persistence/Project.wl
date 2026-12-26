(* ::Package:: *)
(* Project: a system with its orbits, results and history. The object is a value: every operation gives a new project.
   When the project has a location, the operation is also written there before the new project is returned.

     Name.pst/
       manifest-000012.wxf      index; the last three are kept
       journal-000012.bin       operations after that index
       systems/  orbits/  results/      files that are written once
       view.wxf                 state of the panel, never needed to open the project
       lock.wxf                 session that has the project open *)

BeginPackage["EChanLopez`PoincareSectionTools`Persistence`Project`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`",
   "EChanLopez`PoincareSectionTools`Core`OrbitData`", "EChanLopez`PoincareSectionTools`Persistence`Format`", "EChanLopez`PoincareSectionTools`Persistence`Journal`"}];

{projectQ, projectData, operate, saveProject, openProject, checkpoint, setResult, getResult, saveView, closeProject, compactProject, visibleOrbits, visibleKeys, ordinal, canUndoQ, canRedoQ};

Begin["`Private`"];

$ProjectSchema = 1;
$checkpointEvery = 50;
Options[PoincareProject] = {"Name" -> Automatic};

defineObjectMessages[PoincareProject];
Scan[defineMessages[#, {"proj" -> "`1` is not a valid PoincareProject object.", "NotWritable" -> "The project could not be written in `1`.", "NotSerializable" -> "The project has expressions that cannot be stored safely, such as symbols without a definition in the system.",
    "loc" -> "`1` is not a valid location for a project.", "exists" -> "There is another project in `1`.", "ReadOnly" -> "The project is open in another session, so it can only be read."}] &, {PoincareProject, PoincareProjectSave, PoincareProjectOpen}];
defineMessages[PoincareProject, {"orbits" -> "The orbits must be PoincareOrbitData objects.", "prop" -> "`1` is not a property of the project.", "name" -> "The name of the project must be a string without the characters \\ / : * ? \" < > |."}];
defineMessages[PoincareProjectOpen, {"NoProject" -> "There is no project in `1`.", "NewerFormat" -> "The project in `1` was written by a newer version of the paclet. Nothing was changed.", "Damaged" -> "The project in `1` cannot be read.",
   "recovered" -> "The project in `1` was recovered with problems; see the property \"Problems\"."}];

projectQ[PoincareProject[_Integer, d_Association]] := KeyExistsQ[d, "ID"] && KeyExistsQ[d, "Done"];
projectQ[_] := False;
projectData[PoincareProject[_Integer, d_Association]] := d;
make[d_] := PoincareProject[$ProjectSchema, d];
nameQ[n_] := StringQ[n] && StringLength[n] > 0 && StringFreeQ[n, Characters["\\/:*?\"<>|"]];

(* OptionsPattern also matches {}, so both forms go to one function *)
PoincareProject[sys_?systemQ, opts : OptionsPattern[]] := create[sys, {}, Flatten[{opts}]];
PoincareProject[sys_?systemQ, orbits_List, opts : OptionsPattern[]] := create[sys, orbits, Flatten[{opts}]];
create[sys_, orbits_, opts_] := catchFor[PoincareProject, Module[{p, name},
   checkOptions[PoincareProject, opts]; name = Replace[optionValues[PoincareProject, opts]["Name"], Automatic -> "Untitled"];
   If[! nameQ[name], fail["name"]];
   If[! AllTrue[orbits, orbitQ], fail["orbits"]];
   Scan[requireCompatible[sys, #["System"]] &, orbits];
   p = make[<|"ID" -> CreateUUID[], "Name" -> name, "System" -> sys, "Orbits" -> <||>, "Results" -> <||>, "Done" -> {}, "Undone" -> {}, "Counter" -> 0, "View" -> <||>, "Location" -> None, "Generation" -> 0, "Pending" -> 0, "Files" -> <||>, "Access" -> "Write", "Problems" -> {}|>];
   Fold[operate[#1, "Add", #2] &, p, orbits]]];

(* ---- history ----
   Done holds the operations in force and Undone the ones that can be redone. The orbits on view follow from Done. *)
key[o_] := {o["ID"], o["Revision"]};
step[v_, op_] := Switch[op["Operation"],
  "Add", Append[v, op["Key"]],
  "Delete", DeleteCases[v, Alternatives @@ op["Keys"]],
  "Extend", v /. op["Key"] -> op["New"],
  _, v];
visibleKeys[p_] := visibleKeys[p, projectData[p]["Done"]];
visibleKeys[p_, done_] := Fold[step, {}, done];
visibleOrbits[p_] := Lookup[projectData[p]["Orbits"], Map[Key, visibleKeys[p]]] // Select[orbitQ];
canUndoQ[p_] := projectData[p]["Done"] =!= {};
canRedoQ[p_] := projectData[p]["Undone"] =!= {};
(* number of the operation that added the orbit: it does not change when other orbits are deleted *)
ordinal[p_, id_] := With[{i = SelectFirst[Join[projectData[p]["Done"], projectData[p]["Undone"]], #["Operation"] === "Add" && First[#["Key"]] === id &]}, If[MissingQ[i], 1, i["Number"]]];

apply[d_, r_] := Module[{e = d, op = r},
  Switch[r["Operation"],
    "Undo", If[e["Done"] =!= {}, e["Undone"] = Append[e["Undone"], Last[e["Done"]]]; e["Done"] = Most[e["Done"]]],
    "Redo", If[e["Undone"] =!= {}, e["Done"] = Append[e["Done"], Last[e["Undone"]]]; e["Undone"] = Most[e["Undone"]]],
    "Result", Null,
    _, e["Counter"]++; e["Done"] = Append[e["Done"], Append[op, "Number" -> e["Counter"]]]; e["Undone"] = {}];
  e];

(* operate[project, "Add", orbit], [.., "Delete", ids], [.., "Extend", new], [.., "Undo"], [.., "Redo"] *)
operate[p_, name_, arg_ : None] := Module[{d = projectData[p], r, k, entry},
  r = Switch[name,
    "Add", k = key[arg]; <|"Operation" -> "Add", "Key" -> k|>,
    "Extend", k = key[arg]; <|"Operation" -> "Extend", "Key" -> SelectFirst[visibleKeys[p], First[#] === arg["ID"] &], "New" -> k|>,
    "Delete", <|"Operation" -> "Delete", "Keys" -> Select[visibleKeys[p], MemberQ[arg, First[#]] &]|>,
    _, <|"Operation" -> name|>];
  If[MatchQ[r, KeyValuePattern["Keys" -> {}]] || (name === "Undo" && ! canUndoQ[p]) || (name === "Redo" && ! canRedoQ[p]), Return[p]];
  If[MemberQ[{"Add", "Extend"}, name], d["Orbits"] = Append[d["Orbits"], k -> arg]];
  If[d["Location"] =!= None && d["Access"] === "Write",
    If[MemberQ[{"Add", "Extend"}, name], entry = writeOrbit[d["Location"], arg]; d["Files"] = Append[d["Files"], k -> entry]; r = Append[r, "File" -> entry]];
    log[d, r]];
  d = apply[d, r]; d["Pending"]++;
  finish[d]];
finish[d_] := If[d["Location"] =!= None && d["Access"] === "Write" && d["Pending"] >= $checkpointEvery, checkpoint[make[d]], make[d]];
log[d_, r_] := If[! appendRecord[journalName[d["Location"], d["Generation"]], r], fail["NotWritable", {d["Location"]}]];

(* ---- results of costly analyses, stored for one revision of an orbit and one set of options ---- *)
resultKey[orbit_, name_, options_] := {orbit["ID"], orbit["Revision"], name, Hash[options, "SHA256", "HexString"]};
getResult[p_, orbit_, name_, options_ : <||>] := Lookup[projectData[p]["Results"], Key[resultKey[orbit, name, options]], Missing["NotComputed"]];
setResult[p_, orbit_, name_, value_, options_ : <||>] := Module[{d = projectData[p], k = resultKey[orbit, name, options], entry},
  If[KeyExistsQ[d["Results"], k], Return[p]];
  d["Results"] = Append[d["Results"], k -> value];
  If[d["Location"] =!= None && d["Access"] === "Write", entry = writeResult[d["Location"], k, value]; d["Files"] = Append[d["Files"], k -> entry]; log[d, <|"Operation" -> "Result", "Key" -> k, "File" -> entry|>]];
  d["Pending"]++; finish[d]];

(* ---- files ---- *)
manifestName[loc_, n_] := FileNameJoin[{loc, "manifest-" <> IntegerString[n, 10, 6] <> ".wxf"}];
journalName[loc_, n_] := FileNameJoin[{loc, "journal-" <> IntegerString[n, 10, 6] <> ".bin"}];
store[path_, format_, data_, loc_] := With[{r = writeFile[path, format, data]}, If[r =!= True && r =!= "Exists", fail["NotWritable", {loc}]]];
writeSystem[loc_, sys_] := store[FileNameJoin[{loc, "systems", sys["ID"] <> ".wxf"}], "System", Normal[sys], loc];
(* on disk an orbit refers to its system by the identifier, and in memory all orbits share one object *)
packOrbit[o_] := Append[Normal[o], "System" -> o["System"]["ID"]];
writeOrbit[loc_, o_] := With[{name = o["ID"] <> ".r" <> ToString[o["Revision"]] <> ".wxf"}, writeSystem[loc, o["System"]]; store[FileNameJoin[{loc, "orbits", name}], "Orbit", packOrbit[o], loc];
   <|"Name" -> name, "Point" -> o["ProjectionPoint"], "Branch" -> o["Seed"]["InitialBranch"], "Time" -> o["RequestedTime"]|>];
packResult[v_] := v /. s_PoincareSystem?systemQ :> <|"SystemReference" -> s["ID"], "SystemData" -> Normal[s]|>;
unpackResult[v_] := v /. <|"SystemReference" -> _, "SystemData" -> a_|> :> PoincareSystem[a];
writeResult[loc_, k_, v_] := With[{name = k[[1]] <> ".r" <> ToString[k[[2]]] <> "." <> k[[3]] <> "." <> StringTake[k[[4]], 12] <> ".wxf"}, store[FileNameJoin[{loc, "results", name}], "Result", packResult[v] /. o_PoincareOrbitData?orbitQ :> <|"OrbitReference" -> o["ID"]|>, loc]; <|"Name" -> name|>];

manifest[d_] := Append[KeyTake[d, {"ID", "Name", "Done", "Undone", "Counter", "Files"}], "System" -> d["System"]["ID"]] // MapAt[Normal, #, Key["Files"]] &;

(* a new index and an empty journal; earlier generations are removed only after the new one can be read *)
checkpoint[p_] := Module[{d = projectData[p], n, loc},
  loc = d["Location"]; If[loc === None || d["Access"] =!= "Write", Return[p]];
  n = d["Generation"] + 1;
  While[FileExistsQ[manifestName[loc, n]] || FileExistsQ[journalName[loc, n]], n++];
  store[manifestName[loc, n], "Manifest", manifest[d], loc];
  If[AssociationQ[readFile[manifestName[loc, n], "Manifest"]],
    Scan[Quiet[DeleteFile[#]] &, Select[FileNames[{"manifest-*.wxf", "journal-*.bin"}, loc], generation[#] <= n - 3 &]]];
  d["Generation"] = n; d["Pending"] = 0;
  make[d]];
generation[f_] := FromDigits[StringTake[FileBaseName[f], -6]];

(* the state of the panel: losing it never prevents opening the project *)
saveView[p_, view_] := Module[{d = projectData[p], f},
  d["View"] = view;
  If[d["Location"] =!= None && d["Access"] === "Write", f = FileNameJoin[{d["Location"], "view.wxf"}]; If[FileExistsQ[f], Quiet[DeleteFile[f]]]; writeFile[f, "View", view]];
  make[d]];

(* ---- one session writes ---- *)
lockFile[loc_] := FileNameJoin[{loc, "lock.wxf"}];
lockedQ[loc_] := With[{l = readFile[lockFile[loc], "Lock"]}, AssociationQ[l] && ! (l["Machine"] === $MachineName && (l["Process"] === $ProcessID || ! aliveQ[l["Process"]]))];
aliveQ[pid_] := ! MatchQ[Quiet[SystemProcesses["ProcessID" -> pid]], {} | $Failed | _SystemProcesses];
lock[loc_] := (Quiet[If[FileExistsQ[lockFile[loc]], DeleteFile[lockFile[loc]]]]; writeFile[lockFile[loc], "Lock", <|"Machine" -> $MachineName, "Process" -> $ProcessID|>]);
closeProject[p_] := With[{q = If[projectData[p]["Pending"] > 0, checkpoint[p], p], loc = projectData[p]["Location"]}, If[loc =!= None && projectData[p]["Access"] === "Write", Quiet[DeleteFile[lockFile[loc]]]]; q];

(* ---- save ---- *)
singleQ[loc_] := StringEndsQ[loc, ".wxf"];
PoincareProjectSave[p_] := catchFor[PoincareProjectSave, check[p]; If[projectData[p]["Location"] === None, saveProject[p, defaultLocation[projectData[p]["Name"]]], saveProject[p, projectData[p]["Location"]]]];
PoincareProjectSave[p_, loc_] := catchFor[PoincareProjectSave, check[p]; If[! StringQ[loc] && Head[loc] =!= File, fail["loc", {loc}]]; saveProject[p, ExpandFileName[Replace[loc, File[f_] :> f]]]];
check[p_] := If[! projectQ[p], fail["proj", {Short[p]}]];
defaultLocation[name_] := FileNameJoin[{Directory[], name <> ".pst"}];

saveProject[p_, loc_] := Module[{d = projectData[p], old},
  If[singleQ[loc], exportFile[p, loc]; Return[p]];
  If[d["Location"] === loc, If[d["Access"] =!= "Write", fail["ReadOnly"]]; Return[checkpoint[p]]];
  old = newest[loc];
  If[AssociationQ[old] && old["ID"] =!= d["ID"], fail["exists", {loc}]];
  If[DirectoryQ[loc] && lockedQ[loc], fail["ReadOnly"]];
  If[! DirectoryQ[loc] && Quiet[CreateDirectory[loc]] === $Failed, fail["NotWritable", {loc}]];
  writeSystem[loc, d["System"]];
  d["Files"] = Join[Association[KeyValueMap[#1 -> writeOrbit[loc, #2] &, Select[d["Orbits"], orbitQ]]], Association[KeyValueMap[#1 -> writeResult[loc, #1, #2] &, d["Results"]]]];
  lock[loc];
  d["Location"] = loc; d["Access"] = "Write"; d["Generation"] = Max[0, Map[generation, FileNames["manifest-*.wxf", loc]]];
  With[{q = checkpoint[make[d]]}, If[d["View"] === <||>, q, saveView[q, d["View"]]]]];
newest[loc_] := If[DirectoryQ[loc], SelectFirst[Map[readFile[#, "Manifest"] &, ReverseSort[FileNames["manifest-*.wxf", loc]]], AssociationQ, None], None];

(* the whole project in one compressed file, to send it *)
exportFile[p_, loc_] := Module[{d = projectData[p], bytes, r},
  bytes = encode["Archive", <|"Manifest" -> manifest[Append[d, "Files" -> <||>]], "Systems" -> DeleteDuplicates[Prepend[Map[Normal[#["System"]] &, Values[Select[d["Orbits"], orbitQ]]], Normal[d["System"]]]],
      "Orbits" -> Map[packOrbit, Values[Select[d["Orbits"], orbitQ]]], "Results" -> Normal[Map[packResult[#] /. o_PoincareOrbitData?orbitQ :> <|"OrbitReference" -> o["ID"]|> &, d["Results"]]], "View" -> d["View"]|>];
  (* an existing file is replaced only when the new one is complete *)
  r = loc <> ".new"; Quiet[If[FileExistsQ[r], DeleteFile[r]]];
  If[writeBytes[r, bytes] =!= True, fail["NotWritable", {loc}]];
  If[FileExistsQ[loc] && Quiet[DeleteFile[loc]] === $Failed, fail["NotWritable", {loc}]];
  RenameFile[r, loc]];

(* ---- open ---- *)
PoincareProjectOpen[loc_] := catchFor[PoincareProjectOpen, Module[{p, path},
   If[! StringQ[loc] && Head[loc] =!= File, fail["loc", {loc}]];
   path = ExpandFileName[Replace[loc, File[f_] :> f]];
   p = openProject[path];
   If[projectData[p]["Problems"] =!= {}, Message[PoincareProjectOpen::recovered, path]];
   If[projectData[p]["Access"] === "Read", Message[PoincareProjectOpen::ReadOnly]];
   p]];

readSystem[a_] := With[{s = Quiet[PoincareSystem[a]]}, If[systemQ[s], s, None]];
readOrbit[a_, systems_] := With[{o = Quiet[PoincareOrbitData[Append[a, "System" -> Lookup[systems, a["System"], None]]]]}, If[orbitQ[o], o, None]];

openProject[loc_] := Which[singleQ[loc] && FileExistsQ[loc], openFile[loc], DirectoryQ[loc], openFolder[loc], True, fail["NoProject", {loc}]];

openFile[loc_] := Module[{a = readFile[loc, "Archive"], m, systems, orbits},
  If[StringQ[a], fail[If[a === "NewerFormat", a, "Damaged"], {loc}]];
  m = a["Manifest"]; systems = Association[Map[#["ID"] -> readSystem[#] &, a["Systems"]]]; orbits = DeleteCases[Map[readOrbit[#, systems] &, a["Orbits"]], None];
  make[Join[KeyTake[m, {"ID", "Name", "Done", "Undone", "Counter"}], <|"System" -> systems[m["System"]], "Orbits" -> Association[Map[key[#] -> # &, orbits]], "Results" -> Map[unpackResult, Association[a["Results"]]], "View" -> a["View"],
      "Location" -> None, "Generation" -> 0, "Pending" -> 0, "Files" -> <||>, "Access" -> "Write", "Problems" -> {}|>]]];

(* the newest index that can be read, and the journals written since then *)
openFolder[loc_] := Module[{ms = ReverseSort[FileNames["manifest-*.wxf", loc]], tried, i, m, n, last, d, problems = {}, systems, sys, records, ok, entries, orbits, results, access, path, view},
  tried = Map[# -> readFile[#, "Manifest"] &, ms];
  If[ms === {}, fail["NoProject", {loc}]];
  If[MemberQ[Values[tried], "NewerFormat"], fail["NewerFormat", {loc}]];
  i = FirstPosition[tried, _ -> _Association, None, {1}, Heads -> False];
  If[i === None, fail["Damaged", {loc}]];
  problems = Map[<|"Problem" -> "DamagedIndex", "File" -> FileNameTake[First[#]]|> &, Take[tried, First[i] - 1]];
  m = Last[tried[[First[i]]]]; n = generation[ms[[First[i]]]]; last = Max[Map[generation, FileNames[{"manifest-*.wxf", "journal-*.bin"}, loc]]];
  systems = Association[Map[With[{a = readFile[#, "System"]}, If[AssociationQ[a], With[{s = readSystem[a]}, If[s === None, Nothing, s["ID"] -> s]], Nothing]] &, FileNames["*.wxf", FileNameJoin[{loc, "systems"}]]]];
  sys = Lookup[systems, m["System"], None];
  If[sys === None, fail["Damaged", {loc}]];
  d = Join[KeyTake[m, {"ID", "Name", "Done", "Undone", "Counter"}], <|"System" -> sys, "Files" -> Association[m["Files"]]|>];
  Do[{records, ok} = readRecords[journalName[loc, k]];
    Scan[Function[r, If[KeyExistsQ[r, "File"], d["Files"] = Append[d["Files"], Lookup[r, "New", r["Key"]] -> r["File"]]]; d = apply[d, r]], records];
    (* the records after a broken one depend on it, so nothing later is used *)
    If[! ok, AppendTo[problems, <|"Problem" -> "IncompleteJournal", "File" -> FileNameTake[journalName[loc, k]], "RecordsRecovered" -> Length[records]|>]; Break[]], {k, n, last}];
  entries = d["Files"];
  orbits = Association[KeyValueMap[Function[{k, e}, path = FileNameJoin[{loc, "orbits", e["Name"]}]; With[{a = readFile[path, "Orbit"]}, With[{o = If[AssociationQ[a], readOrbit[a, systems], None]},
        If[o === None, AppendTo[problems, Join[<|"Problem" -> If[a === "Absent", "MissingOrbit", "DamagedOrbit"], "File" -> e["Name"]|>, KeyTake[e, {"Point", "Branch", "Time"}]]]; Nothing, k -> o]]]], KeySelect[entries, Length[#] == 2 &]]];
  results = Association[KeyValueMap[Function[{k, e}, With[{a = readFile[FileNameJoin[{loc, "results", e["Name"]}], "Result"]}, If[StringQ[a], AppendTo[problems, <|"Problem" -> "DamagedResult", "File" -> e["Name"]|>]; Nothing, k -> unpackResult[a]]]], KeySelect[entries, Length[#] == 4 &]]];
  view = readFile[FileNameJoin[{loc, "view.wxf"}], "View"];
  access = If[lockedQ[loc], "Read", If[lock[loc] === True, "Write", "Read"]];
  d = Join[d, <|"Orbits" -> orbits, "Results" -> results, "View" -> If[AssociationQ[view], view, <||>], "Location" -> loc, "Generation" -> last, "Pending" -> 0, "Access" -> access, "Problems" -> problems|>];
  (* after a recovery, or with a journal in use, a new index is written so that later operations have a clean journal *)
  If[access === "Write" && (problems =!= {} || FileExistsQ[journalName[loc, last]]), checkpoint[make[d]], make[d]]];

(* removes the orbits that are not on view, and with them the possibility to undo; only on request *)
compactProject[p_] := Module[{d = projectData[p], v = visibleKeys[p], loc},
  loc = d["Location"];
  d["Done"] = MapIndexed[<|"Operation" -> "Add", "Key" -> #1, "Number" -> ordinal[p, First[#1]]|> &, v]; d["Undone"] = {};
  d["Orbits"] = KeySelect[d["Orbits"], MemberQ[v, #] &]; d["Results"] = KeySelect[d["Results"], MemberQ[v, Take[#, 2]] &];
  d["Files"] = KeySelect[d["Files"], MemberQ[v, Take[#, 2]] &];
  With[{q = checkpoint[make[d]]}, If[loc =!= None && d["Access"] === "Write",
      Scan[Quiet[DeleteFile[#]] &, Complement[FileNames["*.wxf", {FileNameJoin[{loc, "orbits"}], FileNameJoin[{loc, "results"}]}], Join[Map[FileNameJoin[{loc, "orbits", #["Name"]}] &, Values[KeySelect[d["Files"], Length[#] == 2 &]]], Map[FileNameJoin[{loc, "results", #["Name"]}] &, Values[KeySelect[d["Files"], Length[#] == 4 &]]]]]];
      (* older indexes refer to files that no longer exist *)
      Scan[Quiet[DeleteFile[#]] &, Select[FileNames[{"manifest-*.wxf", "journal-*.bin"}, loc], generation[#] < projectData[q]["Generation"] &]]]; q]];

(* ---- the object ---- *)
$properties = {"ID", "Name", "System", "Orbits", "AllOrbits", "History", "Results", "View", "Location", "Access", "Problems", "SavedQ", "Properties"};
(p : PoincareProject[_Integer, d_Association])[q_String] := Switch[q,
   "Orbits", visibleOrbits[p], "AllOrbits", Values[d["Orbits"]], "History", d["Done"], "SavedQ", d["Location"] =!= None, "Properties", $properties,
   _, If[MemberQ[$properties, q], d[q], Message[PoincareProject::prop, q]; Missing["UnknownProperty", q]]];
PoincareProject /: MakeBoxes[p : PoincareProject[_Integer, d_Association], form : (StandardForm | TraditionalForm)] /; projectQ[p] :=
  summaryBox[PoincareProject, p, None, {{"Name", d["Name"]}, {"Orbits", Length[visibleKeys[p]]}, {"Energy", d["System"]["Energy"]}}, {{"Location", If[d["Location"] === None, "in memory", d["Location"]]}, {"Access", d["Access"]}, {"Problems", Length[d["Problems"]]}}, form];

End[];
EndPackage[];

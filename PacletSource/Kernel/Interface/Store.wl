(* ::Package:: *)
(* Store: the projects that are open in this kernel, by identifier. The panel keeps only the identifier; every change goes
   through these functions, which return a message for the status bar instead of issuing it. *)

BeginPackage["EChanLopez`PoincareSectionTools`Interface`Store`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`", "EChanLopez`PoincareSectionTools`Core`OrbitData`",
   "EChanLopez`PoincareSectionTools`Persistence`Project`"}];

{current, put, openQ, attach, addPoint, changeOrbit, deleteOrbit, undo, redo, extend, analyse, saveNow, saveAs, relocate, locate, projectsFolder, orbitAt, orbitCount, nearestOrbit, checkpointAll, $unsaved, registerPath, copyData, copied, copy, $copies, blockOf, $blockSize, setView, releaseProject};

Begin["`Private`"];

(* loading the paclet again does not discard the open projects *)
If[! AssociationQ[$open], $open = <||>];
openQ[id_] := KeyExistsQ[$open, id];
current[id_] := $open[id];
put[p_] := ($open[p["ID"]] = p; p["ID"]);
orbitCount[id_] := If[openQ[id], Length[visibleKeys[current[id]]], 0];
orbitAt[id_, i_] := With[{o = current[id]["Orbits"]}, If[IntegerQ[i] && 1 <= i <= Length[o], o[[i]], None]];

(* ---- places ---- *)
$folder = FileNameJoin[{$UserBaseDirectory, "ApplicationData", "PoincareSectionTools"}];
$unsaved = FileNameJoin[{$folder, "Unsaved"}];
(* where a project was last seen on this computer; it is used only if it is not next to the notebook *)
registerPath[id_, path_] := Module[{f = FileNameJoin[{$folder, "Registry", id <> ".txt"}]},
  If[! DirectoryQ[DirectoryName[f]], Quiet[CreateDirectory[DirectoryName[f]]]]; Quiet[Export[f, path, "Text", CharacterEncoding -> "UTF-8"]]];
registered[id_] := With[{f = FileNameJoin[{$folder, "Registry", id <> ".txt"}]}, If[FileExistsQ[f], Quiet[Import[f, "Text", CharacterEncoding -> "UTF-8"]], None]];
projectsFolder[None] := $unsaved;
projectsFolder[notebook_] := FileNameJoin[{DirectoryName[notebook], FileBaseName[notebook] <> "_projects"}];
freeName[folder_, name_] := Module[{n = 1, f = FileNameJoin[{folder, name <> ".pst"}]}, While[FileExistsQ[f], n++; f = FileNameJoin[{folder, name <> "-" <> ToString[n] <> ".pst"}]]; f];

(* the folder of a project: next to the notebook, or where it was last seen *)
locate[id_, relative_, notebook_] := Module[{c},
  c = Select[{If[StringQ[relative] && StringQ[notebook], FileNameJoin[{DirectoryName[notebook], relative}], None], registered[id]}, StringQ[#] && DirectoryQ[#] &];
  If[c === {}, None, First[c]]];

(* {id, message}: opens the project if this kernel does not have it; nothing is integrated *)
attach[id_, relative_, notebook_] := Module[{path, p},
  If[openQ[id], Return[{id, ""}]];
  path = locate[id, relative, notebook];
  If[path === None, Return[{None, "NotFound"}]];
  p = Quiet[PoincareProjectOpen[path]];
  If[! projectQ[p], Return[{None, "NotReadable"}]];
  If[p["ID"] =!= id, Return[{None, "NotFound"}]];
  put[p]; registerPath[id, path];
  {id, Which[p["Problems"] =!= {}, "Recovered with " <> ToString[Length[p["Problems"]]] <> " problem(s)", p["Access"] === "Read", "Open in another session: read only", True, ""]}];

(* ---- operations ---- the message is "" if everything went well *)
reason[Failure[tag_, a_]] := StringReplace[StringTemplate[Lookup[a, "MessageTemplate", tag]] @@ Map[ToString, Lookup[a, "MessageParameters", {}]], "\n" -> " "];
reason[_] := "The operation could not be completed.";
(* an operation that cannot be written is kept in memory, and the panel says so *)
apply[id_, f_] := Module[{p = current[id], q}, q = Quiet[catchFor[PoincareProject, f[p]]];
  If[projectQ[q], put[q]; "", q = f[inMemory[p]]; If[projectQ[q], put[q]; "The disk cannot be written; the changes are only in memory", reason[q]]]];
inMemory[p_] := PoincareProject[1, Append[projectData[p], "Access" -> "Read"]];

firstPlace[id_, notebook_, autosave_] := If[TrueQ[autosave] && current[id]["Location"] === None && current[id]["Access"] === "Write",
   With[{q = Quiet[PoincareProjectSave[current[id], freeName[projectsFolder[notebook], current[id]["Name"]]]]}, If[projectQ[q], put[q]; registerPath[id, q["Location"]]; "", "The project could not be saved"]], ""];

(* integrates the orbit of a click: {message, reconstruction}, where the second one is given for an ambiguous point *)
addPoint[id_, point_, tmax_, options_, notebook_, autosave_] := Module[{o = Quiet[PoincareOrbit[current[id]["System"], point, tmax, Sequence @@ options]], m},
  If[MatchQ[o, Failure["AmbiguousLift", _]], Return[{"The point has several lifts; choose one in the tab Roots", o[[2]]["Reconstruction"]}]];
  If[! orbitQ[o], Return[{reason[o], None}]];
  m = apply[id, operate[#, "Add", o] &];
  {Which[m =!= "", m, o["Status"] === "IntegrationFailure", "The integration stopped at t = " <> ToString[Round[o["FinalTime"], 0.1]], o["IntegrationQuality"] === "Poor", "Large energy error", True, firstPlace[id, notebook, autosave]], None}];
changeOrbit[id_, o_] := apply[id, operate[#, "Extend", o] &];
deleteOrbit[id_, ids_] := apply[id, operate[#, "Delete", ids] &];
undo[id_] := apply[id, operate[#, "Undo"] &];
redo[id_] := apply[id, operate[#, "Redo"] &];
extend[id_, i_, dt_] := With[{o = orbitAt[id, i]}, If[o === None, "Select an orbit first", With[{n = Quiet[ExtendPoincareOrbit[o, dt]]}, If[orbitQ[n], changeOrbit[id, n], reason[n]]]]];
setView[id_, view_] := If[openQ[id] && current[id]["Location"] =!= None, put[saveView[current[id], view]]];

$analyses = <|"Chaos indicators" -> PoincareChaosIndicators, "Periodic orbits" -> PoincarePeriodicOrbits, "Revalidation" -> PoincareOrbitRevalidation, "Rotation number" -> PoincareRotationNumber,
   "Recurrence" -> PoincareRecurrenceStatistics, "Box dimension" -> PoincareBoxCountingDimension, "Fill fraction" -> PoincareFillFraction|>;
analyse[id_, i_, name_] := Module[{o = orbitAt[id, i], f = $analyses[name], r},
  If[o === None, Return["Select an orbit first"]];
  If[! MissingQ[getResult[current[id], o, SymbolName[f]]], Return[""]];
  r = Quiet[f[o]];
  If[! AssociationQ[r], Return[reason[r]]];
  apply[id, setResult[#, o, SymbolName[f], r] &]];

(* the orbit with the point nearest to a click, in units of the range *)
nearestOrbit[id_, p_, range_] := Module[{os = current[id]["Orbits"], s = N[range[[All, 2]] - range[[All, 1]]], d},
  If[os === {}, Return[None]];
  d = Map[With[{q = #["Section"]}, If[q === {}, Infinity, Min[((q[[All, 1]] - p[[1]])/s[[1]])^2 + ((q[[All, 2]] - p[[2]])/s[[2]])^2]]] &, os];
  With[{i = First[Ordering[d, 1]]}, If[d[[i]] < 0.05^2, i, None]]];

(* ---- blocks ---- the orbits are drawn in blocks, so that a new orbit does not send the others again *)
$blockSize = 25;
blockOf[id_, k_, last_] := With[{o = current[id]["Orbits"]}, If[(k - 1) $blockSize >= Length[o], {}, o[[(k - 1) $blockSize + 1 ;; If[k === last, Length[o], Min[k $blockSize, Length[o]]]]]]];

(* ---- saving ---- *)
saveNow[id_, notebook_] := Module[{p = current[id], q, near = projectsFolder[notebook]},
  (* a project that began in a notebook without a name moves next to it once the notebook has one *)
  q = Quiet[Which[p["Location"] === None, PoincareProjectSave[p, freeName[near, p["Name"]]],
     notebook =!= None && StringStartsQ[p["Location"], $unsaved], PoincareProjectSave[p, freeName[near, p["Name"]]], True, PoincareProjectSave[p]]];
  If[projectQ[q], put[q]; registerPath[id, q["Location"]]; "Saved", reason[q]]];
saveAs[id_, path_] := With[{q = Quiet[PoincareProjectSave[current[id], path]]}, If[! projectQ[q], reason[q], If[! StringEndsQ[path, ".wxf"], put[q]; registerPath[id, q["Location"]]]; "Saved"]];
relocate[id_, path_] := With[{p = Quiet[PoincareProjectOpen[path]]}, If[projectQ[p], put[p]; registerPath[p["ID"], p["Location"] /. None -> path]; {p["ID"], ""}, {id, reason[p]}]];
checkpointAll[] := Scan[If[projectData[#]["Pending"] > 0, put[checkpoint[#]]] &, Values[$open]];
releaseProject[id_] := If[openQ[id], closeProject[current[id]]; $open = KeyDrop[$open, id]];

$copies = {"Initial points", "Initial states", "Selected orbit", "All the data"};
(* what each command copies; the initial points can be given to the option "InitialPoints" *)
copied[id_, _, "Initial points"] := Map[#["ProjectionPoint"] &, current[id]["Orbits"]];
copied[id_, _, "Initial states"] := Map[#["InitialState"] &, current[id]["Orbits"]];
copied[id_, i_, "Selected orbit"] := With[{o = orbitAt[id, i]}, If[o === None, None, <|"InitialPoint" -> o["ProjectionPoint"], "Variables" -> o["System"]["Variables"], "InitialState" -> o["InitialState"], "FinalTime" -> o["FinalTime"], "Section" -> o["Section"]|>]];
copied[id_, _, "All the data"] := copyData[id];
copy[id_, i_, what_, name_] := With[{n = orbitCount[id], d = If[orbitCount[id] === 0, None, copied[id, i, what]]}, If[d === None, If[n === 0, "There are no orbits to copy", "Select an orbit first"],
    CopyToClipboard[If[AssociationQ[d], Iconize[d, name], d]];
    Switch[what, "Selected orbit", "Copied: orbit " <> ToString[i], "All the data", "Copied: all the data", _, "Copied: " <> ToLowerCase[what] <> " of " <> ToString[n] <> If[n === 1, " orbit", " orbits"]]]];
copyData[id_] := With[{p = current[id]}, <|"Name" -> p["Name"], "Energy" -> p["System"]["Energy"], "Section" -> p["System"]["Labels"][[3]], "Plane" -> Most[p["System"]["Labels"]],
    "InitialPoints" -> Map[#["ProjectionPoint"] &, p["Orbits"]], "InitialStates" -> Map[#["InitialState"] &, p["Orbits"]], "Orbits" -> Map[#["Section"] &, p["Orbits"]]|>];

End[];
EndPackage[];

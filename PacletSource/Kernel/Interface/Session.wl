(* ::Package:: *)
(* Session: ClickPoincarePlot2D. The DynamicModule keeps the identifier of the project and the state of the view, never
   the orbits. Three rules make it fast and safe:
     - each layer has its own Dynamic: selecting, dragging and zooming do not evaluate the orbits, and a new orbit
       evaluates only the last block of them;
     - a click stores its point at once (D6), and the integrations are made one by one from a queue;
     - no Dynamic shows anything before the initialization has ended (variable ready, which is not saved). In a new
       kernel the paclet is not loaded at that moment, so until then only symbols of the system are used. *)

BeginPackage["EChanLopez`PoincareSectionTools`Interface`Session`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`", "EChanLopez`PoincareSectionTools`Core`Integration`", "EChanLopez`PoincareSectionTools`Core`OrbitData`",
   "EChanLopez`PoincareSectionTools`Persistence`Project`", "EChanLopez`PoincareSectionTools`Visualization`Plots`", "EChanLopez`PoincareSectionTools`Visualization`OrbitReport`",
   "EChanLopez`PoincareSectionTools`Interface`Store`", "EChanLopez`PoincareSectionTools`Interface`Panel`"}];

{enqueue, step, changed, initialize, notebookFile, relativePath};

Begin["`Private`"];

$orbitOptions = DeleteCases[Keys[Options[PoincareOrbit]], "ReconstructionOptions"];
$systemOptions = {"SectionCondition", "ProjectionPeriods", "ReconstructionOptions"};
Options[ClickPoincarePlot2D] = Join[FilterRules[Options[PoincareOrbit], $orbitOptions], Options[PoincareSystem], {"InitialPoints" -> {}, "Project" -> Automatic, "Autosave" -> True, "PanelSize" -> Automatic, PlotStyle -> Automatic, AxesLabel -> Automatic}];
defineObjectMessages[ClickPoincarePlot2D];
defineMessages[ClickPoincarePlot2D, {"tmax" -> "The integration time `1` must be a positive real number.", "size" -> "The value of the option \"PanelSize\" must be Automatic, \"Standard\" or \"Compact\"; `1` was given.",
   "points" -> "The value of the option \"InitialPoints\" must be a list of pairs {u, v}.", "args" -> "The arguments after the projection must be a range {{umin, umax}, {vmin, vmax}}, a condition and a name, each at most once."}];

(* ---- arguments ---- *)
ClickPoincarePlot2D[p_?projectQ, opts : OptionsPattern[]] := ClickPoincarePlot2D[p, Lookup[p["View"], "Time", If[p["Orbits"] === {}, 300, First[p["Orbits"]]["RequestedTime"]]], opts];
ClickPoincarePlot2D[p_?projectQ, tmax_?NumericQ, opts : OptionsPattern[]] := catchFor[ClickPoincarePlot2D, build[p, tmax, {opts}]];
ClickPoincarePlot2D[sys_?systemQ, tmax_, opts : OptionsPattern[]] := catchFor[ClickPoincarePlot2D, start[sys, tmax, Automatic, {opts}]];
(* the form of the Wolfram Function Repository, with the range, the condition and the name in any order *)
ClickPoincarePlot2D[odes_List, h_, energy_, t_Symbol, tmax_, cross_, plane : {_, _}, rest___] := catchFor[ClickPoincarePlot2D, Module[{args, o, name, range, cond, sys},
   o = Select[Flatten[{rest}], MatchQ[#, _Rule | _RuleDelayed] &];
   args = Select[{rest}, ! MatchQ[#, _Rule | _RuleDelayed | {(_Rule | _RuleDelayed) ...}] &];
   name = Select[args, StringQ]; range = Select[args, rangeQ]; cond = Select[args, ! StringQ[#] && ! rangeQ[#] &];
   If[Max[Length /@ {name, range, cond}] > 1 || MatchQ[cond, {_List | _?NumericQ}], fail["args"]];
   checkOptions[ClickPoincarePlot2D, o];
   o = Join[If[range === {}, {}, {"ProjectionRange" -> First[range]}], If[cond === {} || First[cond] === Automatic, {}, {"SectionCondition" -> First[cond]}], o];
   sys = PoincareSystem[odes, h, energy, t, cross, plane, Sequence @@ FilterRules[o, Options[PoincareSystem]]];
   If[! systemQ[sys], Return[sys, Module]];
   start[sys, tmax, If[name === {}, Automatic, First[name]], DeleteCases[o, (Alternatives @@ $systemOptions -> _)]]]];

start[sys0_, tmax_, name_, opts_] := Module[{o, p, sys = sys0},
  checkOptions[ClickPoincarePlot2D, opts]; o = optionValues[ClickPoincarePlot2D, opts];
  (* these options belong to the system, which already exists *)
  Scan[If[KeyExistsQ[Association[opts], #], fail["opt", {#, o[#]}]] &, $systemOptions];
  If[rangeQ[o["ProjectionRange"]], sys = PoincareSystem[sys, "ProjectionRange" -> o["ProjectionRange"]]];
  p = Which[o["Project"] === Automatic, None, StringQ[o["Project"]] || Head[o["Project"]] === File, If[DirectoryQ[ExpandFileName[o["Project"] /. File[f_] :> f]], PoincareProjectOpen[o["Project"]], None], True, fail["opt", {"Project", o["Project"]}]];
  If[p =!= None && ! projectQ[p], Return[p]];
  If[p === None, p = PoincareProject[sys, "Name" -> If[StringQ[name], StringTake[StringDelete[name, Characters["\\/:*?\"<>|"]], UpTo[60]], "Untitled"]];
    If[! projectQ[p], Return[p]]; If[StringQ[o["Project"]], p = PoincareProjectSave[p, o["Project"]]], requireCompatible[sys, p["System"]]];
  build[p, tmax, opts]];

build[p0_, tmax_, opts_] := Module[{o, p = p0, sys = p0["System"], run, points, skipped, range, size, labels},
  checkOptions[ClickPoincarePlot2D, opts]; o = optionValues[ClickPoincarePlot2D, opts];
  If[! (realQ[tmax] && tmax > 0), fail["tmax", {tmax}]];
  If[! (ListQ[o["InitialPoints"]] && AllTrue[o["InitialPoints"], realVectorQ[#, 2] &]), fail["points"]];
  If[! MemberQ[{Automatic, "Standard", "Compact"}, o["PanelSize"]], fail["size", {o["PanelSize"]}]];
  require[BooleanQ[o["Autosave"]], "Autosave", o["Autosave"]];
  run = Normal[KeyTake[o, $orbitOptions]]; checkIntegration[o];
  points = initialOrbits[sys, o["InitialPoints"], tmax, run];
  skipped = Length[o["InitialPoints"]] - Length[points];
  p = Fold[operate[#1, "Add", #2] &, p, points];
  range = plotRangeFor[sys, Join @@ Map[#["Section"] &, p["Orbits"]], o["ProjectionRange"]];
  size = sizes[o["PanelSize"]];
  labels = Replace[o[AxesLabel], Except[{_, _}] -> Most[sys["Labels"]]];
  put[p];
  panel[p["ID"], p["Name"], Normal[sys], tmax, run, TrueQ[o["Autosave"]], range, size, labels, Replace[o[PlotStyle], Automatic -> AbsolutePointSize[1.6]], p["View"], N[o["InitialPoints"]], Switch[skipped, 0, "", 1, "1 initial point was skipped: it has no lift", _, ToString[skipped] <> " initial points were skipped: they have no lift"]]];

(* ---- the notebook ---- *)
notebookFile[] := With[{f = Quiet[NotebookFileName[EvaluationNotebook[]]]}, If[StringQ[f], f, None]];
relativePath[id_, nb_] := With[{l = If[openQ[id], current[id]["Location"], None]}, If[StringQ[l] && StringQ[nb] && StringStartsQ[l, DirectoryName[nb]], StringDrop[l, StringLength[DirectoryName[nb]]], None]];

(* called when the panel is shown: {id, message}. The system is part of the panel, so a project without orbits, which has
   no files, can be created again. The orbits of the option "InitialPoints" are then integrated again. *)
initialize[id_, relative_, name_, sys_, everSaved_, Optional[{points_, tmax_, run_}, {{}, 1, {}}]] := Module[{r = attach[id, relative, notebookFile[]], p},
  If[First[r] =!= None || TrueQ[everSaved], Return[r]];
  p = PoincareProject[PoincareSystem[sys], "Name" -> name];
  put[PoincareProject[1, Append[projectData[Fold[operate[#1, "Add", #2] &, p, initialOrbits[p["System"], points, tmax, run]]], "ID" -> id]]]; {id, ""}];
(* points without a lift are skipped, and the panel tells how many *)
initialOrbits[sys_, points_, tmax_, run_] := If[points === {}, {}, Select[Quiet[PoincareOrbits[sys, points, tmax, Sequence @@ run]], orbitQ]];

(* ---- clicks ---- *)
SetAttributes[{enqueue, changed}, HoldFirst]; SetAttributes[step, HoldAll];
(* the content of each block, as a string; the last block takes all the remaining orbits *)
changed[{rev_, slots__}, id_] := Module[{p, s, n = Length[Hold[slots]]}, rev++; If[! openQ[id], Return[Null]]; p = current[id];
   s = PadRight[Map[Hash[#, "MD5", "HexString"] &, Partition[Map[{#, ordinal[p, First[#]]} &, visibleKeys[p]], UpTo[$blockSize]]], Max[n, Ceiling[orbitCount[id]/$blockSize]], ""];
   assign[{slots}, Append[s[[;; n - 1]], StringJoin[s[[n ;;]]]]]];
SetAttributes[assign, HoldFirst];
assign[{v__}, new_] := MapThread[Function[{old, x}, If[ReleaseHold[old] =!= x, Replace[old, Hold[y_] :> (y = x)]]], {Map[Hold, Unevaluated[{v}]], new}];
$queueLimit = 8;
(* D6: this runs at the moment of the click, and the point travels with its request *)
enqueue[{queue_, note_}, point_, branch_ : None] := If[VectorQ[point, NumericQ] && Length[point] == 2,
   If[Length[queue] >= $queueLimit, note = "The queue is full; wait for the integrations to end", queue = Append[queue, {point, branch}]]];
(* integrates the first request; the change of queue starts the next one *)
step[{queue_, note_, sel_, roots_, saved_}, {revs__}, id_, tmax_, run_, autosave_] := Module[{q, r},
   If[queue === {}, Return[Null]];
   q = First[queue];
   r = addPoint[id, q[[1]], tmax, If[q[[2]] === None, run, Append[DeleteCases[run, "InitialBranch" -> _], "InitialBranch" -> q[[2]]]], notebookFile[], autosave];
   note = r[[1]];
   If[AssociationQ[r[[2]]], roots = r[[2]], sel = orbitCount[id]];
   saved = current[id]["Location"] =!= None; changed[{revs}, id];
   queue = Rest[queue]];

panel[id0_, name_, sys_, tmax_, run_, autosave_, range0_, size_, labels_, style_, view_, points_, note0_] := With[{
   W = size["Width"], H = size["Height"], GW = size["Plot"], IW = size["Inspector"], rows = size["Rows"], title = header[name, current[id0]["System"]],
   relative0 = None, saved0 = (current[id0]["Location"] =!= None), context = "EChanLopez`PoincareSectionTools`", file = If[PacletFind["EChanLopez/PoincareSectionTools"] === {}, $main, None]},
  DynamicModule[{ready = False, id = id0, relative = relative0, saved = saved0, rev = 0, sel = If[orbitCount[id0] > 0, 1, 0], page = 1, range = Lookup[view, "Range", range0], drag = None, tab = 1, mode = "Add",
     layers = Lookup[view, "Layers", {"Region", "Condition", "Periodic"}], queue = {}, note = "", roots = None, lost = False, extra = N[tmax],
     (* one variable for each block of orbits; a block is drawn again only when its variable changes *)
     b1 = "", b2 = "", b3 = "", b4 = "", b5 = "", b6 = "", b7 = "", b8 = "", b9 = "", b10 = "", b11 = "", b12 = "", b13 = "", b14 = "", b15 = "", b16 = "", b17 = "", b18 = "", b19 = "", b20 = ""},
   Deploy[Framed[Column[{
      strip[Row[{title, Spacer[12], Dynamic[If[TrueQ[ready], rev; small[Which[lost, "project not found", saved && current[id]["Access"] === "Write", "\[Bullet] saved", current[id]["Access"] === "Read", "\[Bullet] read only", True, "\[Bullet] not saved"], RGBColor[0.6, 0.9, 0.85]], ""], TrackedSymbols :> {ready, rev, saved, lost}]}], $ink, W, 32],
      strip[Row[{Sequence @@ Map[modeButton[Dynamic[mode], #] &, {"Add", "Select", "Zoom"}],
         button["\[FilledLeftTriangle]", sel = Max[1, sel - 1]], button["\[FilledRightTriangle]", sel = Min[orbitCount[id], sel + 1]], Spacer[4],
         button["Undo", note = undo[id]; sel = Min[sel, orbitCount[id]]; changed[{rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}, id]], button["Redo", note = redo[id]; changed[{rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}, id]],
         button["Extend", note = extend[id, sel, extra]; changed[{rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}, id], Method -> "Queued"],
         button["Delete", With[{o = orbitAt[id, sel]}, If[o =!= None, note = deleteOrbit[id, {o["ID"]}]; sel = Min[sel, orbitCount[id]]; changed[{rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}, id]]]], Spacer[4], button["Fit view", range = range0],
         menu["Analysis", Join[Map[With[{a = #}, a :> (note = analyse[id, sel, a]; tab = 3; changed[{rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}, id])] &, {"Chaos indicators", "Periodic orbits", "Revalidation", "Rotation number", "Recurrence", "Box dimension", "Fill fraction"}],
            {Delimiter, "Orbit report" :> With[{o = orbitAt[id, sel]}, If[o === None, note = "Select an orbit first", CreateDocument[ExpressionCell[PoincareOrbitReport[current[id], o], "Output"], WindowTitle -> "Orbit report", WindowSize -> {780, 640}]]]}]],
         menu["Layers", Map[With[{k = #[[1]]}, #[[2]] :> (layers = If[MemberQ[layers, k], DeleteCases[layers, k], Append[layers, k]])] &, {{"Region", "Admissible region"}, {"Condition", "Boundary of the condition"}, {"Discriminant", "Discriminant"}, {"Periodic", "Periodic orbits"}}]],
         menu["Copy", Map[With[{k = #}, k :> (note = copy[id, sel, k, name])] &, $copies]],
         menu["Project", {"Save now" :> (note = saveNow[id, notebookFile[]]; saved = current[id]["Location"] =!= None; relative = relativePath[id, notebookFile[]]; changed[{rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}, id]),
            "Save as\[Ellipsis]" :> With[{f = SystemDialogInput["FileSave", name <> ".pst"]}, If[StringQ[f], note = saveAs[id, f]; saved = current[id]["Location"] =!= None; relative = relativePath[id, notebookFile[]]; changed[{rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}, id]]],
            "Export in one file\[Ellipsis]" :> With[{f = SystemDialogInput["FileSave", name <> ".pst.wxf"]}, If[StringQ[f], note = saveAs[id, If[StringEndsQ[f, ".wxf"], f, f <> ".wxf"]]]],
            "Open\[Ellipsis]" :> With[{f = SystemDialogInput["Directory"]}, If[StringQ[f], {id, note} = relocate[id, f]; lost = False; saved = True; relative = relativePath[id, notebookFile[]]; sel = 1; page = 1; changed[{rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}, id]]],
            Delimiter, "Remove all orbits" :> (note = deleteOrbit[id, Map[#["ID"] &, current[id]["Orbits"]]]; sel = 0; page = 1; changed[{rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}, id])}]}, Spacer[3]], White, W, 34],
      Grid[{{box[EventHandler[Graphics[{
               Dynamic[If[TrueQ[ready] && ! lost, backgroundLayer[id, range0, layers], {}], TrackedSymbols :> {ready, layers, id, lost}, SynchronousUpdating -> False],
               {style, Dynamic[If[TrueQ[ready] && ! lost, b1; blockLayer[id, 1], {}], TrackedSymbols :> {ready, b1}],
                 Dynamic[If[TrueQ[ready] && ! lost, b2; blockLayer[id, 2], {}], TrackedSymbols :> {ready, b2}],
                 Dynamic[If[TrueQ[ready] && ! lost, b3; blockLayer[id, 3], {}], TrackedSymbols :> {ready, b3}],
                 Dynamic[If[TrueQ[ready] && ! lost, b4; blockLayer[id, 4], {}], TrackedSymbols :> {ready, b4}],
                 Dynamic[If[TrueQ[ready] && ! lost, b5; blockLayer[id, 5], {}], TrackedSymbols :> {ready, b5}],
                 Dynamic[If[TrueQ[ready] && ! lost, b6; blockLayer[id, 6], {}], TrackedSymbols :> {ready, b6}],
                 Dynamic[If[TrueQ[ready] && ! lost, b7; blockLayer[id, 7], {}], TrackedSymbols :> {ready, b7}],
                 Dynamic[If[TrueQ[ready] && ! lost, b8; blockLayer[id, 8], {}], TrackedSymbols :> {ready, b8}],
                 Dynamic[If[TrueQ[ready] && ! lost, b9; blockLayer[id, 9], {}], TrackedSymbols :> {ready, b9}],
                 Dynamic[If[TrueQ[ready] && ! lost, b10; blockLayer[id, 10], {}], TrackedSymbols :> {ready, b10}],
                 Dynamic[If[TrueQ[ready] && ! lost, b11; blockLayer[id, 11], {}], TrackedSymbols :> {ready, b11}],
                 Dynamic[If[TrueQ[ready] && ! lost, b12; blockLayer[id, 12], {}], TrackedSymbols :> {ready, b12}],
                 Dynamic[If[TrueQ[ready] && ! lost, b13; blockLayer[id, 13], {}], TrackedSymbols :> {ready, b13}],
                 Dynamic[If[TrueQ[ready] && ! lost, b14; blockLayer[id, 14], {}], TrackedSymbols :> {ready, b14}],
                 Dynamic[If[TrueQ[ready] && ! lost, b15; blockLayer[id, 15], {}], TrackedSymbols :> {ready, b15}],
                 Dynamic[If[TrueQ[ready] && ! lost, b16; blockLayer[id, 16], {}], TrackedSymbols :> {ready, b16}],
                 Dynamic[If[TrueQ[ready] && ! lost, b17; blockLayer[id, 17], {}], TrackedSymbols :> {ready, b17}],
                 Dynamic[If[TrueQ[ready] && ! lost, b18; blockLayer[id, 18], {}], TrackedSymbols :> {ready, b18}],
                 Dynamic[If[TrueQ[ready] && ! lost, b19; blockLayer[id, 19], {}], TrackedSymbols :> {ready, b19}],
                 Dynamic[If[TrueQ[ready] && ! lost, b20; blockLayer[id, 20], {}], TrackedSymbols :> {ready, b20}]},
               (* the worker: an asynchronous Dynamic that integrates one request each time the queue changes. It is in the graphic
                  because the front end does not update a Dynamic outside the window, and the graphic is visible when it is clicked *)
               Dynamic[If[TrueQ[ready] && ! lost && queue =!= {}, step[{queue, note, sel, roots, saved}, {rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}, id, tmax, run, autosave]; relative = relativePath[id, notebookFile[]]; If[AssociationQ[roots] && StringStartsQ[note, "The point has several"], tab = 4]]; {}, TrackedSymbols :> {ready, queue}, SynchronousUpdating -> False],
               Dynamic[If[TrueQ[ready] && ! lost, rev; overlayLayer[id, sel, drag, layers], {}], TrackedSymbols :> {ready, rev, sel, drag, layers, id, lost}]},
              PlotRange -> Dynamic[range], PlotRangeClipping -> True, Frame -> True, FrameStyle -> Directive[GrayLevel[0.35], 9], FrameLabel -> Map[txt[#, 10] &, labels], AspectRatio -> Full, ImageSize -> {GW - 20, H - 14}, ImagePadding -> {{48, 10}, {34, 8}}],
             {"MouseClicked" :> With[{m = MousePosition["Graphics"]}, Which[! TrueQ[ready] || lost || m === None, Null, CurrentValue["ControlKey"], If[CurrentValue["ShiftKey"], range = range0],
                  mode === "Select" || CurrentValue["ShiftKey"], With[{i = nearestOrbit[id, m, range]}, If[i =!= None, sel = i]], mode === "Add", enqueue[{queue, note}, m]]],
              "MouseDown" :> If[mode === "Zoom" || CurrentValue["ControlKey"], With[{m = MousePosition["Graphics"]}, If[m =!= None, drag = {m, m}]]],
              "MouseDragged" :> If[drag =!= None, With[{m = MousePosition["Graphics"]}, If[m =!= None, drag = {First[drag], m}]]],
              "MouseUp" :> If[drag =!= None, With[{r = Map[Sort, Transpose[drag]]}, drag = None; If[rangeQ[r] && Min[(r[[All, 2]] - r[[All, 1]])/(range[[All, 2]] - range[[All, 1]])] > 0.01, range = r]]]}, PassEventsDown -> False], {GW, H}],
          box[TabView[{small["Orbit"] -> Pane[Dynamic[Which[! TrueQ[ready], Style["Restoring the project\[Ellipsis]", 9, GrayLevel[0.45], FontFamily -> "Helvetica"], lost, lostTab[name, sys, {id, lost, note, saved}, {rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}], True, rev; orbitTab[id, sel]], TrackedSymbols :> {ready, rev, sel, id, lost}], {IW - 44, H - 70}],
              small["Points"] -> Pane[Column[{Dynamic[If[TrueQ[ready] && ! lost, rev; pointsTab[id, page, rows], ""], TrackedSymbols :> {ready, rev, page, id, lost}],
                   Row[{button["\[FilledLeftTriangle]", page = Max[1, page - 1]], Dynamic[If[TrueQ[ready] && ! lost, rev; small["  page " <> ToString[page] <> " of " <> ToString[pages[id, rows]] <> "  "], ""], TrackedSymbols :> {ready, page, rev, id, lost}], button["\[FilledRightTriangle]", page = Min[pages[id, rows], page + 1]]}]}, Spacings -> 0.6], {IW - 44, H - 70}],
              small["Results"] -> Pane[Dynamic[If[TrueQ[ready] && ! lost, rev; resultsTab[id, sel], ""], TrackedSymbols :> {ready, rev, sel, id, lost}], {IW - 44, H - 70}],
              small["Roots"] -> Pane[Dynamic[If[TrueQ[ready] && ! lost, rootsTab[roots, Function[b, enqueue[{queue, note}, roots["ProjectionPoint"], b]; tab = 1]], ""], TrackedSymbols :> {ready, roots, lost}], {IW - 44, H - 70}]}, Dynamic[tab], ImageSize -> {IW - 24, H - 30}], {IW, H}]}}, Spacings -> {0.4, 0}],
      strip[Row[{Dynamic[If[TrueQ[ready] && ! lost, rev; statusLine[id, sel, queue, note], ""], TrackedSymbols :> {ready, rev, sel, queue, note, id, lost}]}], White, W, 24]},
     Spacings -> 0.35], Background -> RGBColor[0.957, 0.965, 0.973], FrameStyle -> RGBColor[0.835, 0.859, 0.882], RoundingRadius -> 7, FrameMargins -> 7]],
   (* the unsaved variables have no value when the panel is shown *)
   Initialization :> (queue = {}; drag = None; roots = None; lost = False; note = ""; If[! MemberQ[$Packages, context], If[Length[PacletFind["EChanLopez/PoincareSectionTools"]] > 0, Needs[context], If[StringQ[file] && FileExistsQ[file], Get[file]]]];
      If[MemberQ[$Packages, context], With[{r = initialize[id, relative, name, sys, saved, {points, tmax, run}]}, lost = First[r] === None; note = Last[r] /. {"NotFound" | "NotReadable" -> "", "" -> note0}; If[! lost, changed[{rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}, id]]]; ready = True]),
   Deinitialization :> If[openQ[id], setView[id, <|"Range" -> range, "Layers" -> layers, "Time" -> tmax|>]; checkpointAll[]],
   SynchronousInitialization -> False, UnsavedVariables :> {ready, drag, queue, note, roots, lost}, SaveDefinitions -> False]];

(* the button of a mode is an ordinary button, with its name in colour while the mode is active; the front end evaluates it *)
modeButton[Dynamic[m_], k_] := Button[Style[k, 9, FontFamily -> "Helvetica", FontWeight -> Dynamic[If[m === k, "Bold", "Plain"]], FontColor -> Dynamic[If[m === k, RGBColor[0.055, 0.486, 0.525], GrayLevel[0]]]],
   m = k, Appearance -> "Palette", ImageSize -> {46, 22}, FrameMargins -> {{2, 2}, {1, 1}}];
menu[name_, items_] := ActionMenu[small[name], items, Appearance -> "Palette", ImageSize -> {Automatic, 22}, Method -> "Queued"];
SetAttributes[lostTab, HoldAll];
lostTab[name_, sys_, {idv_, lost_, note_, saved_}, {revs__}] := Column[{small["The project of this panel was not found next to the notebook.", $muted],
    button["Locate\[Ellipsis]", With[{f = SystemDialogInput["Directory"]}, If[StringQ[f], {idv, note} = relocate[idv, f]; If[openQ[idv], lost = False; saved = True; changed[{revs}, idv]]]], Method -> "Queued"],
    button["Start a new project", With[{p = PoincareProject[PoincareSystem[sys], "Name" -> name]}, idv = put[p]; lost = False; saved = False; rev++], Method -> "Queued"]}, Spacings -> 1];

$main = FileNameJoin[{DirectoryName[$InputFileName, 2], "PoincareSectionTools.wl"}];

End[];
EndPackage[];

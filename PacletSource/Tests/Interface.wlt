(* The parts of the panel that do not need a front end. The sessions with notebooks are tested in Validation/Panel. *)
Get[FileNameJoin[{DirectoryName[$TestFileName], "Systems.wl"}]];
$i = "EChanLopez`PoincareSectionTools`Interface`"; count := EChanLopez`PoincareSectionTools`Core`Integration`$integrationCount;
{put, current, addPoint, undo, redo, orbitCount, deleteOrbit, nearestOrbit, extend, analyse} = Map[Symbol[$i <> "Store`" <> #] &, {"put", "current", "addPoint", "undo", "redo", "orbitCount", "deleteOrbit", "nearestOrbit", "extend", "analyse"}];
{enqueue, step, changed} = Map[Symbol[$i <> "Session`" <> #] &, {"enqueue", "step", "changed"}];
{blockLayer, resetLayerCount, sizes} = Map[Symbol[$i <> "Panel`" <> #] &, {"blockLayer", "resetLayerCount", "sizes"}];

(* D6: three clicks during an integration are three different points, in order *)
VerificationTest[Module[{queue = {}, note = "", sel = 0, roots = None, saved = False, rev = 0, b1 = "", id = put[PoincareProject[hh[1/8]]], pts = {{0.1, 0.}, {0.2, 0.05}, {-0.1, 0.1}}},
   Scan[enqueue[{queue, note}, #] &, pts]; While[queue =!= {}, step[{queue, note, sel, roots, saved}, {rev, b1}, id, 20, {}, False]]; {Map[#["ProjectionPoint"] &, current[id]["Orbits"]] === pts, sel, rev}], {True, 3, 3}, TestID -> "D6-ClicksDuringAnIntegration"];
VerificationTest[Module[{queue = {}, note = ""}, Do[enqueue[{queue, note}, {0.01 k, 0.}], {k, 12}]; {Length[queue], StringQ[note] && note =!= ""}], {8, True}, TestID -> "D6-FullQueueIsReported"];
VerificationTest[Module[{queue = {}, note = ""}, enqueue[{queue, note}, None]; queue], {}, TestID -> "Click-OutsideThePlot"];
(* an ambiguous click offers the lifts, and the choice adds the orbit *)
VerificationTest[Module[{id = put[PoincareProject[hh[1/8, {px[t], py[t]}]]], r}, r = addPoint[id, {0.1, 0.05}, 10, {}, None, False]; {Length[r[[2]]["CompatibleCandidates"]], orbitCount[id], addPoint[id, {0.1, 0.05}, 10, {"InitialBranch" -> {"Forward", 2}}, None, False][[1]], orbitCount[id]}], {3, 0, "", 1}, TestID -> "Click-Ambiguous"];
VerificationTest[Module[{id = put[PoincareProject[hh[1/8]]]}, {StringQ[First[addPoint[id, {0.9, 0.9}, 10, {}, None, False]]], orbitCount[id]}], {True, 0}, TestID -> "Click-OutsideTheRegion"];

$id = put[PoincareProject[hh[1/8], PoincareOrbits[hh[1/8], Table[{0.01 k, 0.}, {k, 60}], 20]]];
(* a new orbit changes only its block *)
VerificationTest[Module[{rev = 0, b1 = "", b2 = "", b3 = "", b4 = "", b5 = "", b6 = "", b7 = "", b8 = "", b9 = "", b10 = "", b11 = "", b12 = "", b13 = "", b14 = "", b15 = "", b16 = "", b17 = "", b18 = "", b19 = "", b20 = "", s1, s2},
   s := {b1, b2, b3, b4}; changed[{rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}, $id]; s1 = s; addPoint[$id, {-0.1, 0.1}, 10, {}, None, False];
   changed[{rev, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20}, $id]; s2 = s; MapThread[SameQ, {s1, s2}]], {True, True, False, True}, TestID -> "Layers-OnlyOneBlockChanges"];
VerificationTest[Total[Map[Length[blockLayer[$id, #]] &, Range[20]]], 61, TestID -> "Layers-AllOrbitsAreDrawn"];
VerificationTest[Module[{c = blockLayer[$id, 2][[All, 1]]}, deleteOrbit[$id, {current[$id]["Orbits"][[1]]["ID"]}]; blockLayer[$id, 2][[;; 24, 1]] === Rest[c]], True, TestID -> "Layers-ColoursDoNotChangeWhenOneIsDeleted"];
VerificationTest[{undo[$id], orbitCount[$id], redo[$id], orbitCount[$id]}, {"", 61, "", 60}, TestID -> "Buttons-UndoRedo"];
VerificationTest[nearestOrbit[$id, {0.05, 0.}, {{-0.5, 0.7}, {-0.6, 0.6}}] =!= None, True, TestID -> "Select-Nearest"];
VerificationTest[Module[{n, a}, a = analyse[$id, 3, "Rotation number"]; n = count; {a, analyse[$id, 3, "Rotation number"], count - n}], {"", "", 0}, TestID -> "Analysis-IsStored"];
VerificationTest[{extend[$id, 1, 5], current[$id]["Orbits"][[1]]["Revision"]}, {"", 2}, TestID -> "Buttons-Extend"];

(* ---- the function ---- *)
VerificationTest[{Head[ClickPoincarePlot2D[hh[1/8], 50]], Head[ClickPoincarePlot2D[PoincareProject[hh[1/8], {PoincareOrbit[hh[1/8], {0.1, 0.}, 10]}]]]}, {DynamicModule, DynamicModule}, TestID -> "Panel-Heads"];
eqs = {x'[t] == px[t], px'[t] == -x[t] - 2 x[t] y[t], y'[t] == py[t], py'[t] == -y[t] - x[t]^2 + y[t]^2}; ham = Function[q, (q[[1]]^2 + q[[2]]^2 + q[[3]]^2 + q[[4]]^2)/2 + q[[1]]^2 q[[3]] - q[[3]]^3/3];
(* the calls of the function in the Wolfram Function Repository, and its forms with a range *)
VerificationTest[Map[Head, {ClickPoincarePlot2D[eqs, ham, 1/8, t, 50, x[t], {y[t], py[t]}], ClickPoincarePlot2D[eqs, ham, 1/8, t, 50, x[t], {y[t], py[t]}, "Name", {PlotStyle -> Red}], ClickPoincarePlot2D[eqs, ham, 1/8, t, 50, x[t], {y[t], py[t]}, px[t] > 0, "Name"],
    ClickPoincarePlot2D[eqs, ham, 1/8, t, 50, x[t], {y[t], py[t]}, {{-1, 1}, {-1, 1}}, "Name"], ClickPoincarePlot2D[eqs, ham, 1/8, t, 50, x[t] == 0, {y[t], y'[t]}, px[t] > 0, "InitialPoints" -> {{0.1, 0.}, {5, 5}}]}], ConstantArray[DynamicModule, 5], TestID -> "Panel-Signatures"];
VerificationTest[ClickPoincarePlot2D[eqs, ham, 1/8, t, 50, x[t], {y[t], py[t]}, "a", "b"], _Failure, {ClickPoincarePlot2D::args}, SameTest -> MatchQ, TestID -> "Panel-RepeatedArguments"];
VerificationTest[ClickPoincarePlot2D[hh[1/8], -1], _Failure, {ClickPoincarePlot2D::tmax}, SameTest -> MatchQ, TestID -> "Panel-InvalidTime"];
VerificationTest[ClickPoincarePlot2D[hh[1/8], 10, "SectionCondition" -> px[t] > 0], _Failure, {ClickPoincarePlot2D::opt}, SameTest -> MatchQ, TestID -> "Panel-OptionOfTheSystem"];
(* the panel keeps the identifier of the project, not the orbits: its size does not grow with them *)
VerificationTest[Module[{o = PoincareOrbits[hh[1/8], {{0.1, 0.}, {0.2, 0.}}, 300]}, Abs[ByteCount[ClickPoincarePlot2D[PoincareProject[hh[1/8], o], 300]] - ByteCount[ClickPoincarePlot2D[PoincareProject[hh[1/8], {First[o]}], 300]]] < 500], True, TestID -> "Panel-DoesNotStoreOrbits"];

(* the error of the first prototype: before the initialization ends the paclet may not be loaded, so a Dynamic must not use
   any of its functions. Each Dynamic of the panel is evaluated here with ready = False. *)
VerificationTest[Module[{d = ClickPoincarePlot2D[hh[1/8], 10], dyn, used},
   dyn = Cases[Extract[d, {2}, Hold], x : HoldPattern[Dynamic[(If | Which)[__], ___]] :> Extract[Unevaluated[x], {1}, Hold], Infinity];
   used = Map[Function[h, Module[{ready}, Block[{EChanLopez`PoincareSectionTools`Interface`Panel`small = Throw["used"] &, $free = True}, ReleaseHold[h /. x_Symbol /; SymbolName[Unevaluated[x]] === "ready" :> False]]]], dyn];
   {Length[dyn] > 25, FreeQ[Map[ToString[#, InputForm] &, used], _String?(StringContainsQ["EChanLopez`"])]}], {True, True}, TestID -> "Ready-NothingOfThePacletIsUsedBefore"];

(* a variable that is not saved has no value when the panel is shown, so the initialization must give it one *)
VerificationTest[Module[{d = ClickPoincarePlot2D[hh[1/8], 10], code},
   code = ToString[InputForm[d]];
   AllTrue[{"queue", "drag", "roots", "lost", "note"}, StringContainsQ[StringDrop[code, First[First[StringPosition[code, "Initialization :>"]]] - 1], RegularExpression[#1 <> "\\$*\\d* = "]] &]], True, TestID -> "Unsaved-GetTheirValue"];

(* a panel that was never saved gets the orbits of its initial points again in a new kernel *)
VerificationTest[With[{s = hh[1/8], S = "EChanLopez`PoincareSectionTools`Interface`"}, Module[{id = CreateUUID[], r},
   r = Symbol[S <> "Session`initialize"][id, None, "Test", Normal[s], False, {{{0.1, 0.}, {0.2, 0.1}, {0., 2.}}, 20, {}}];
   {r, Symbol[S <> "Store`orbitCount"][id]} === {{id, ""}, 2}]], True, TestID -> "Unsaved-InitialPointsAgain"];
VerificationTest[StringContainsQ[ToString[InputForm[ClickPoincarePlot2D[hh[1/8], 10, "InitialPoints" -> {{0.1, 0.}, {0., 2.}}]]], "1 initial point was skipped"], True, TestID -> "InitialPoints-SkippedAreTold"];

VerificationTest[With[{S = "EChanLopez`PoincareSectionTools`Interface`Store`"}, Module[{id, pts = {{0.1, 0.}, {0.2, 0.1}}, c = Symbol[S <> "copied"]},
   id = Symbol[S <> "put"][PoincareProject[hh[1/8], PoincareOrbits[hh[1/8], pts, 20]]];
   {c[id, 1, "Initial points"] == pts, Dimensions[c[id, 1, "Initial states"]], c[id, 2, "Selected orbit"]["InitialPoint"] == pts[[2]], c[id, 0, "Selected orbit"], Length[c[id, 1, "All the data"]["Orbits"]]}]],
  {True, {2, 4}, True, None, 2}, TestID -> "Copy-Contents"];

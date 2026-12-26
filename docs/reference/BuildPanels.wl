(* Draws the panels that appear in the documentation, with a front end and a kernel of their own. The pictures go to
   build/panels, where BuildReference.wl and BuildDocuments.wl look for them. Run it first.
     wolfram -script BuildPanels.wl [new]      with "new", all of them are drawn again *)
$libraryOnly = True; Get[FileNameJoin[{DirectoryName[$InputFileName], "BuildReference.wl"}]];
If[! DirectoryQ[$panels], CreateDirectory[$panels]];
load = "Get[\"" <> StringReplace[FileNameJoin[{$root, "PacletSource", "Kernel", "PoincareSectionTools.wl"}], "\\" -> "/"] <> "\"];";
(* for each input that opens a panel: the cumulative code, which names the picture, and the code that draws it, without the
   panels before it, so that the only output is this panel *)
runs[l_] := Module[{all = "", quiet = "", out = {}}, Scan[Function[c, all = all <> c <> "\n";
     If[StringStartsQ[c, "ClickPoincarePlot2D"], AppendTo[out, {all, quiet <> c}], If[! StringStartsQ[c, "Needs"], quiet = quiet <> c <> If[StringEndsQ[c, ";"], "\n", ";\n"]]]], Cases[l, {"i:", c_} :> c]]; out];
fromPages = Join @@ Map[runs, SplitBy[pages["ClickPoincarePlot2D"], MemberQ[{"---", "sub:", "section:"}, First[#]] &]];
fromDocuments = Join @@ Map[Function[f, runs[Map[{#[[1]], #[[2]]} &, documentItems[f]]]], {"tutorial", "examples"}];
waitFor[nb_, limit_] := Module[{c = {}, t = AbsoluteTime[]}, While[c === {} && AbsoluteTime[] - t < limit, Pause[1]; c = Cells[nb, CellStyle -> "Output"]]; c];
draw[{name_, code_}] := Module[{file = FileNameJoin[{$panels, Hash[name, "MD5", "HexString"] <> ".png"}], nb, c, box, copy, i},
  If[FileExistsQ[file] && ! MemberQ[$CommandLine, "new"], Return["kept"]];
  nb = NotebookPut[Notebook[{Cell[BoxData[parse[load <> "\n" <> code]], "Input"]}, Evaluator -> "Local", Visible -> False]];
  SelectionMove[nb, All, Notebook]; FrontEndTokenExecute[nb, "EvaluateNotebook"];
  c = waitFor[nb, 240]; If[c === {}, NotebookClose[nb]; Return["no output"]];
  box = NotebookRead[Last[c]];
  If[FreeQ[box, DynamicModuleBox], NotebookClose[nb]; Return["not a panel"]];
  copy = NotebookPut[Notebook[{Cell[First[box], "Text", CellMargins -> 0, ShowCellBracket -> False]}, Evaluator -> "Local", Visible -> False, WindowSize -> {980, 800}, StyleDefinitions -> "Default.nb"]];
  Do[Rasterize[copy]; Pause[2], {4}];
  i = Rasterize[copy, "Image", ImageResolution -> 144]; NotebookClose[copy]; NotebookClose[nb];
  Export[file, ImagePad[ImageCrop[i], 4, White]]; ImageDimensions[i]];
UsingFrontEnd[Scan[Print[draw[#], "  ", StringTake[Last[#], -Min[90, StringLength[Last[#]]]]] &, DeleteDuplicates[Join[fromPages, fromDocuments]]]];
Print["END"];

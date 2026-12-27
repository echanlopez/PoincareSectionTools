(* Builds the reference pages from the text files of this folder. Every example is evaluated here, in a context of its
   own, so no output is written by hand.
     wolfram -script BuildReference.wl                 all pages
     wolfram -script BuildReference.wl PoincareOrbit   some pages
   Lines of the text files:
     # name      usage: template | text      note: text      key2: name | meaning      row: text | text      opt: name | default | meaning
     section: title     sub: title     t: text     i: input     ---  new group     see: names     cite: keys of references.wl     key: words
   $...$ in a text is an expression in template style, where sub[a,b], dot[x], root[x], frac[a,b] and abs[x] are a subscript, a
   derivative with respect to the time, a square root, a fraction and an absolute value. {@key} is a reference with its link. *)
$here = DirectoryName[$InputFileName]; $root = ParentDirectory[$here, 2];
$paclet = "EChanLopez/PoincareSectionTools"; $context = "EChanLopez`PoincareSectionTools`";
Get[FileNameJoin[{$root, "PacletSource", "Kernel", "PoincareSectionTools.wl"}]];
$symbols = Select[Names[$context <> "*"], StringFreeQ[#, "`"] || StringStartsQ[#, $context] &] // Map[Last[StringSplit[#, "`"]] &];
$panels = FileNameJoin[{$root, "build", "panels"}];
macros = Get[FileNameJoin[{$here, "macros.wl"}]]; references = Get[FileNameJoin[{$here, "references.wl"}]];

(* ---- reading ---- *)
prefixes = "# " | "usage: " | "note: " | "key2: " | "row: " | "opt: " | "section: " | "sub: " | "t: " | "i: " | "see: " | "cite: " | "key: " | "---";
expand[s_] := StringRiffle[Map[Lookup[macros, #, #] &, StringSplit[s, "\n"]], "\n"];
items[s_] := Module[{out = {}}, Scan[Function[l, If[StringStartsQ[l, prefixes], AppendTo[out, l], If[StringTrim[l] =!= "", out[[-1]] = out[[-1]] <> "\n" <> l]]], StringSplit[expand[s], "\n"]];
   Map[If[StringStartsQ[#, "---"], {"---", ""}, With[{k = First[StringCases[#, StartOfString ~~ Shortest[p__] ~~ " " :> p]]}, {k, StringDrop[#, StringLength[k] + 1]}]] &, out]];
pages := pages = Module[{all = Join @@ Map[items[Import[#, "Text", CharacterEncoding -> "UTF-8"]] &, FileNames["*.txt", $here]]}, Association[Map[#[[1, 2]] -> Rest[#] &, Split[all, #2[[1]] =!= "#" &]]]];
(* the files of the folder documents: title, subtitle, author, h (section), p (text), b (item), r (reference), f (function), i *)
documentItems[f_] := Module[{out = {}}, Scan[Function[l, If[StringMatchQ[l, ("title:" | "subtitle:" | "author:" | "h:" | "p:" | "b:" | "r:" | "f:" | "i:") ~~ " " ~~ __], AppendTo[out, {First[StringCases[l, StartOfString ~~ k : (LetterCharacter ..  ~~ ":") :> k]], StringReplace[l, StartOfString ~~ LetterCharacter .. ~~ ": " -> ""]}],
     If[StringTrim[l] =!= "", out[[-1, 2]] = out[[-1, 2]] <> "\n" <> l]]], StringSplit[Import[FileNameJoin[{$here, "documents", f <> ".txt"}], "Text", CharacterEncoding -> "UTF-8"], "\n"]]; out];
fields[s_] := StringTrim[StringSplit[s, " | "]];

(* ---- boxes ---- *)
cid[] := CellID -> RandomInteger[{10^6, 10^9 - 1}];
(* powers of numbers in the texts are written as superscripts *)
powers[b_] := b //. RowBox[{a_, "^", e_}] :> SuperscriptBox[a, e];
(* the notation of the texts *)
notation[b_] := b //. {RowBox[{"sub", "[", RowBox[{a_, ",", c_}], "]"}] :> SubscriptBox[a, c], RowBox[{"dot", "[", a_, "]"}] :> OverscriptBox[a, "."], RowBox[{"root", "[", a_, "]"}] :> SqrtBox[a],
    RowBox[{"frac", "[", RowBox[{a_, ",", c_}], "]"}] :> FractionBox[a, c], RowBox[{"abs", "[", a_, "]"}] :> RowBox[{"\[LeftBracketingBar]", a, "\[RightBracketingBar]"}]};
signs = <|"<=" -> "\[LessEqual]", ">=" -> "\[GreaterEqual]", "!=" -> "\[NotEqual]"|>;
parse[code_] := With[{b = MathLink`CallFrontEnd[FrontEnd`UndocumentedTestFEParserPacket[code, True]]}, b[[1, 1]] //. RowBox[{x_String}] :> x];
link[s_] := ButtonBox[s, BaseStyle -> "Link", ButtonData -> "paclet:" <> If[MemberQ[$symbols, s], $paclet <> "/", ""] <> "ref/" <> s];
italic[s_] := StyleBox[s, "TI"];
subscripts = <|"px" -> {"p", "x"}, "py" -> {"p", "y"}, "pz" -> {"p", "z"}, "tmax" -> {"t", "max"}, "umin" -> {"u", "min"}, "umax" -> {"u", "max"}, "vmin" -> {"v", "min"}, "vmax" -> {"v", "max"}, "u1" -> {"u", "1"}, "v1" -> {"v", "1"}, "e1" -> {"e", "1"}, "ui" -> {"u", "i"}, "vi" -> {"v", "i"},
   "ei" -> {"e", "i"}, "ind1" -> {"ind", "1"}, "indi" -> {"ind", "i"}, "res1" -> {"res", "1"}, "resi" -> {"res", "i"}|>;
greek = <|"omega" -> "\[Omega]"|>;
indexed[s_] := StringCases[s, StartOfString ~~ a : (LetterCharacter ..) ~~ n : (DigitCharacter ..) ~~ EndOfString :> SubscriptBox[italic[a], StyleBox[n, "TR"]]];
token[s_] := Which[KeyExistsQ[signs, s], signs[s], StringMatchQ[s, LetterCharacter], italic[s], KeyExistsQ[subscripts, s], With[{p = subscripts[s]}, SubscriptBox[italic[p[[1]]], If[StringLength[p[[2]]] === 1 && LetterQ[p[[2]]], italic[p[[2]]], StyleBox[p[[2]], "TR"]]]], KeyExistsQ[greek, s], italic[greek[s]], indexed[s] =!= {}, First[indexed[s]],
   MemberQ[$symbols, s], link[s], StringMatchQ[s, LetterCharacter ~~ WordCharacter ...] && NameQ["System`" <> s] && UpperCaseQ[StringTake[s, 1]], link[s], StringMatchQ[s, LetterCharacter ~~ WordCharacter ...], italic[s], s === "...", "\[Ellipsis]", True, s];
template[code_] := Replace[parse[code] /. {s_String :> token[s]} /. (ButtonData -> x_) :> (ButtonData -> x), x_ :> x];
templateBoxes[code_] := Module[{f}, f[RowBox[l_List]] := RowBox[Map[f, l]]; f[(h : SuperscriptBox | SubscriptBox | FractionBox)[a_, b_]] := h[f[a], f[b]]; f[OverscriptBox[a_, b_]] := OverscriptBox[f[a], b]; f[SqrtBox[a_]] := SqrtBox[f[a]]; f[s_String] := token[s]; f[x_] := x; f[notation[powers[parse[code]]]] //. SuperscriptBox[SubscriptBox[a_, b_], c_] :> SubsuperscriptBox[a, b, c]];
inline[code_] := Cell[BoxData[templateBoxes[code]], "InlineFormula"];
(* quoted names are code too *)
web[s_, u_] := ButtonBox[s, BaseStyle -> "Hyperlink", ButtonData -> {URL[u], None}];
citation[k_] := If[KeyExistsQ[references, k], web[references[k][[1]], references[k][[3]]], AppendTo[$bad, {"reference", k}]; k];
text[s_] := With[{l = DeleteCases[StringSplit[s, {"$" ~~ Shortest[c__] ~~ "$" :> inline[c], "{@" ~~ k : (WordCharacter ..) ~~ "}" :> citation[k], "\"" ~~ c : (LetterCharacter ~~ WordCharacter ...) ~~ "\"" :> Cell[BoxData["\"\<" <> c <> "\>\""], "InlineFormula"]}], ""]}, If[MatchQ[l, {_String}], First[l], TextData[l]]];

(* ---- evaluation ---- *)
messageCell[name_, tag_, txt_] := Cell[BoxData[TemplateBox[{name, tag, "\"" <> StringReplace[txt, {"\\" -> "\\\\", "\"" -> "\\\""}] <> "\"", 2, 1, 1, RandomInteger[10^18], "Local"}, "MessageTemplate"]], "Message", "MSG", cid[]];
messageText[HoldComplete[Message[MessageName[s_, t_, ___], a___]]] := Module[{tpl = MessageName[s, t]}, If[! StringQ[tpl], tpl = MessageName[General, t]];
   {SymbolName[Unevaluated[s]], ToString[t], StringTake[ToString[StringForm[tpl, Sequence @@ Map[Short[#, 1] &, ReleaseHold /@ {a}]], OutputForm, PageWidth -> 10000], UpTo[260]]}];
$messages = {}; $bad = {};
note[m_] := With[{h = Replace[m, Hold[x_, True] :> HoldComplete[x]]}, If[Head[h] === HoldComplete, AppendTo[$messages, h]]];
drawn[e_] := ! FreeQ[e, _Graphics | _Graphics3D | _Legended | _Dataset | _GraphicsGrid | _Image] && FreeQ[Head[e], PoincareOrbitData | PoincareSystem | PoincareProject | Failure];
(* The web pages of the Paclet Repository are generated on a server with limited time, so the images are kept small: at most 1.2 pixels
   per point of the displayed width, and color levels in steps of 8. White stays white. *)
light[i_, w_] := Module[{a = RemoveAlphaChannel[i, White], n = Round[1.2 w]}, If[n < First[ImageDimensions[a]], a = ImageResize[a, n, Resampling -> "Lanczos"]];
   Image[NumericArray[Clip[8 Round[Normal[ImageData[ColorConvert[a, "RGB"], "Byte"]]/8], {0, 255}], "UnsignedInteger8"], "Byte", ColorSpace -> "RGB", ImageSize -> w]];
picture[e_] := Module[{i = Rasterize[Style[e, "Output"], "Image", ImageResolution -> 144, ImageFormattingWidth -> 1400, Background -> White]}, ToBoxes[light[i, Round[Min[First[ImageDimensions[i]]/2, 560]]]]];
outputBoxes[e_, code_] := Which[Head[e] === DynamicModule, panel[code], drawn[e], picture[e], True, ToBoxes[e, StandardForm]];
(* a panel is drawn by the front end with a kernel of its own; see BuildPanels.wl *)
panel[code_] := With[{f = FileNameJoin[{$panels, Hash[code, "MD5", "HexString"] <> ".png"}]}, If[FileExistsQ[f], With[{i = Import[f]}, ToBoxes[light[i, Round[Min[First[ImageDimensions[i]]/2, 620]]]]], AppendTo[$bad, "panel not drawn"]; "\"panel\""]];
evaluate[inputs_List, page_] := Block[{$Context = "PoincareExample`", $ContextPath = {$context, "System`"}, $line = 0, all = ""}, Module[{out},
   out = Join @@ Map[Function[code, Module[{v, cells, b}, $line++; all = all <> code <> "\n"; $messages = {};
        v = Internal`HandlerBlock[{"Message", note}, ToExpression[code, InputForm]];
        If[v === $Failed && $messages === {}, AppendTo[$bad, {page, code}]];
        cells = Join[{Cell[BoxData[parse[code]], "Input", CellLabel -> "In[" <> ToString[$line] <> "]:=", cid[]]}, Map[messageCell @@ messageText[#] &, $messages],
           If[v === Null, {}, {Cell[BoxData[outputBoxes[v, all]], "Output", CellLabel -> "Out[" <> ToString[$line] <> "]=", cid[]]}]];
        If[$messages =!= {}, Print["   message  ", page, "  ", Map[messageText, $messages]]];
        log[page, code, v];
        If[Length[cells] === 1, cells, {Cell[CellGroupData[cells, Open]]}]]], inputs];
   Quiet[Remove["PoincareExample`*"]]; out]];
$log = OpenWrite[FileNameJoin[{$root, "build", "reference-" <> ToString[$ProcessID] <> ".log"}], CharacterEncoding -> "UTF-8"];
log[page_, code_, v_] := WriteString[$log, page, " >> ", StringTake[code, -Min[110, StringLength[code]]] // StringReplace["\n" -> " "], "\n      ", If[drawn[v], "PICTURE", StringTake[ToString[Short[v, 3], OutputForm, PageWidth -> 400], UpTo[420]] // StringReplace["\n" -> " "]], "\n"];

(* ---- examples ---- a group is a list of t and i items; its inputs are evaluated together *)
group[l_, page_] := Module[{in = Cases[l, {"i:", c_} :> c], ev, k = 0}, ev = evaluate1[in, page]; Map[If[#[[1]] === "t:", Cell[text[#[[2]]], "ExampleText", cid[]], k++; ev[[k]]] &, l]];
evaluate1[in_, page_] := With[{e = evaluate[in, page]}, e];
reset[label_, style_] := Cell[BoxData[InterpretationBox[Cell[label, style], $Line = 0; Null]], style, cid[]];
groups[l_, page_] := Join @@ Riffle[Map[group[#, page] &, DeleteCases[SplitBy[l, First[#] === "---" &], {{"---", _} ..}]], {{reset["\t", "ExampleDelimiter"]}}];
sectionBody[l_, page_] := Module[{s = Split[l, #2[[1]] =!= "sub:" &]}, Join @@ Map[If[#[[1, 1]] === "sub:", {Cell[CellGroupData[Prepend[groups[Rest[#], page], subhead[#[[1, 2]]]], Open]]}, groups[#, page]] &, s]];
subhead[s_] := With[{c = If[StringStartsQ[s, "\""], Cell[BoxData["\"\<" <> StringTrim[s, "\""] <> "\>\""], "ExampleSubsection"], Cell[s, "ExampleSubsection"]]}, Cell[BoxData[InterpretationBox[c, $Line = 0; Null]], "ExampleSubsection", cid[]]];

(* ---- page ---- *)
more[id_, hint_] := Cell[BoxData[TemplateBox[{id, Cell[BoxData[FrameBox[Cell[hint, "MoreInfoText"], BaseStyle -> "IFrameBox"]], "MoreInfoTextOuter"]}, "MoreInfoOpenerButtonTemplate"]]];
open[cells_] := Cell[CellGroupData[cells, Open]]; closed[cells_] := Cell[CellGroupData[cells, Closed]];
$sections = {"Scope", "Generalizations & Extensions", "Options", "Applications", "Properties & Relations", "Possible Issues", "Interactive Examples", "Neat Examples"};
seeLink[s_] := Cell[BoxData[link[s]], "InlineSeeAlsoFunction", TaggingRules -> {"PageType" -> "Function"}];
(* the reference, with its DOI as a link *)
address[u_] := StringReplace[u, "https://doi.org/" -> "DOI: "];
fullReference[k_, style_] := With[{r = references[k]}, If[style === "RelatedLinks", Cell[TextData[web[r[[2]] <> If[StringContainsQ[r[[3]], "doi.org"], ". " <> address[r[[3]]], ""], r[[3]]]], style, cid[]], Cell[TextData[{r[[2]] <> ". ", web[address[r[[3]]], r[[3]]]}], style, cid[]]]];
related[name_] := Map[fullReference[#, "RelatedLinks"] &, cited[name]];
cited[name_] := If[KeyExistsQ[pages, name], StringTrim[StringSplit[First[Cases[pages[name], {"cite:", c_} :> c], "chan2026"], ","]], {"chan2026", "wfr2025"}];
optionName[s_] := If[StringStartsQ[s, "\""], Cell[BoxData["\"\<" <> StringTrim[s, "\""] <> "\>\""], "TableText", LineBreakWithin -> False], link[s]];
cellText[s_] := Cell[text[s], "TableText"];
page[name_] := Module[{l = pages[name], head, ex, secs, usage, notes, opts, keys},
  head = TakeWhile[l, First[#] =!= "section:" &]; ex = Select[Drop[l, Length[head]], ! MemberQ[{"see:", "cite:", "key:"}, First[#]] &];
  secs = Association[Map[#[[1, 2]] -> Rest[#] &, Split[ex, #2[[1]] =!= "section:" &]]];
  usage = Riffle[Map[With[{f = fields[#]}, {Cell["   ", "ModInfo"], Cell[BoxData[templateBoxes[StringTrim[f[[1]], "$"]]], "InlineFormula"], " \[LineSeparator]", Replace[text[f[[2]]], {TextData[x_] :> Sequence @@ x}]}] &, Cases[head, {"usage:", u_} :> u]], "\n"] // Flatten[#, 1] &;
  opts = Map[fields, Cases[head, {"opt:", o_} :> o]];
  notes = Join @@ Map[If[#[[1, 1]] === "key2:", {Cell[BoxData[GridBox[Map[With[{f = fields[#[[2]]]}, {Cell["      ", "ModInfo"], Cell[BoxData["\"\<" <> StringTrim[f[[1]], "\""] <> "\>\""], "TableText"], cellText[f[[2]]]}] &, #]]], "2ColumnTableMod", cid[]]}, If[#[[1, 1]] === "row:", {Cell[BoxData[GridBox[Map[With[{f = fields[#[[2]]]}, {Cell["      ", "ModInfo"], cellText[f[[1]]], cellText[f[[2]]]}] &, #]]], "2ColumnTableMod", cid[]]}, Map[Cell[text[#[[2]]], "Notes", cid[]] &, #]]] &,
     SplitBy[Select[head, MemberQ[{"note:", "key2:", "row:"}, First[#]] &], First]];
  If[opts =!= {}, notes = Join[notes, {Cell["The following options can be given:", "Notes", cid[]], Cell[BoxData[GridBox[Map[{Cell["      ", "ModInfo"], optionName[#[[1]]], templateBoxes[#[[2]]], cellText[#[[3]]]} &, opts]]], "3ColumnTableMod", cid[]]}]];
  Notebook[{
    open[Join[{Cell[name, "ObjectName", cid[]], Cell[TextData[usage], "Usage", cid[]]}, notes]],
    open[{Cell[TextData[{"See Also", more["SeeAlso", "Insert links to any related reference (function) pages."]}], "SeeAlsoSection", cid[]], Cell[TextData[Riffle[Map[seeLink, StringTrim[StringSplit[First[Cases[l, {"see:", s_} :> s]], ","]]], StyleBox[" \[FilledVerySmallSquare] ", "InlineSeparator"]]], "SeeAlso", cid[]]}],
    open[{Cell[TextData[{"Tech Notes", more["TechNotes", "Insert links to related tech notes."]}], "TechNotesSection", cid[]], Cell[TextData[ButtonBox["Exploring a Poincar\[EAcute] Section", BaseStyle -> "Link", ButtonData -> "paclet:" <> $paclet <> "/tutorial/ExploringAPoincareSection"]], "Tutorials", cid[]]}],
    open[{Cell["Related Guides", "MoreAboutSection", cid[]], Cell[TextData[ButtonBox["Poincar\[EAcute] Section Tools", BaseStyle -> "Link", ButtonData -> "paclet:" <> $paclet <> "/guide/PoincareSectionTools"]], "MoreAbout", cid[]]}],
    open[Prepend[related[name], Cell[TextData[{"Related Links", more["RelatedLinks", "Insert links to any related page, including web pages."]}], "RelatedLinksSection", cid[]]]],
    open[{Cell[TextData[{"Examples Initialization", more["ExamplesInitialization", "Input that is to be evaluated before any examples are run, e.g. Needs[\[Ellipsis]]."]}], "ExamplesInitializationSection", cid[]], Cell[BoxData[RowBox[{"Needs", "[", "\"\<" <> $context <> "\>\"", "]"}]], "ExampleInitialization", cid[]]}],
    open[Prepend[sectionBody[secs["Basic Examples"], name], Cell[BoxData[InterpretationBox[GridBox[{{StyleBox[RowBox[{"Basic", " ", "Examples"}], "PrimaryExamplesSection"], ButtonBox[RowBox[{RowBox[{"More", " ", "Examples"}], " ", "\[RightTriangle]"}], BaseStyle -> "ExtendedExamplesLink", ButtonData :> "ExtendedExamples"]}}], $Line = 0; Null]], "PrimaryExamplesSection", cid[]]]],
    open[Prepend[Map[If[KeyExistsQ[secs, #], open[Prepend[sectionBody[secs[#], name], reset[#, "ExampleSection"]]], reset[#, "ExampleSection"]] &, $sections], Cell[TextData[{"More Examples", more["MoreExamples", "Extended examples in standardized sections."]}], "ExtendedExamplesSection", CellTags -> "ExtendedExamples", cid[]]]],
    metadata["Symbol", "ref/" <> name, StringTrim[StringSplit[First[Cases[l, {"key:", s_} :> s]], ","]], True]},
   WindowSize -> {900, 700}, TaggingRules -> <|"Paclet" -> $paclet|>, StyleDefinitions -> FrontEnd`FileName[{"Wolfram"}, "FunctionPageStylesExt.nb", CharacterEncoding -> "UTF-8"]]];
metadata[type_, uri_, words_, templates_ : False] := open[Join[{Cell["Metadata", "MetadataSection", cid[]],
    Cell[TextData[{"New in: ", Cell["0.1", "HistoryData", CellTags -> "New"], " | Modified in: ", Cell[" ", "HistoryData", CellTags -> "Modified"], " | Obsolete in: ", Cell[" ", "HistoryData", CellTags -> "Obsolete"]}], "History", cid[]],
    closed[{Cell[If[templates, TextData[{"Categorization", more["Metadata", "Metadata such as page URI, context, and type of documentation page."]}], "Categorization"], "CategorizationSection", cid[]], Cell[type, "Categorization", CellLabel -> "Entity Type", cid[]], Cell[$paclet, "Categorization", CellLabel -> "Paclet Name", cid[]],
      Cell[$context, "Categorization", CellLabel -> "Context", cid[]], Cell[$paclet <> "/" <> uri, "Categorization", CellLabel -> "URI", cid[]]}],
    closed[Prepend[Map[Cell[#, "Keywords", cid[]] &, words], Cell["Keywords", "KeywordsSection", cid[]]]]},
   If[templates, {closed[Prepend[Map[Cell[BoxData[""], "Template", CellLabel -> #, cid[]] &, {"Additional Function Template", "Arguments Pattern", "Local Variables", "Color Equal Signs"}], Cell["Syntax Templates", "TemplatesSection", cid[]]]]}, {}]]];

save[nb_, file_] := Module[{o}, If[! DirectoryQ[DirectoryName[file]], CreateDirectory[DirectoryName[file]]]; o = NotebookPut[Append[nb, Visible -> False]]; NotebookSave[o, file]; NotebookClose[o]; makeVisible[file]];
(* the notebooks are written without a window, and must open with one *)
makeVisible[file_] := Module[{s = ByteArrayToString[ReadByteArray[file]], h}, h = OpenWrite[file, BinaryFormat -> True]; BinaryWrite[h, StringToByteArray[StringReplace[s, "Visible->False" -> "Visible->True "]]]; Close[h]; file];
$docs = FileNameJoin[{$root, "PacletSource", "Documentation", "English"}];
If[! TrueQ[$libraryOnly], UsingFrontEnd[
   Do[With[{t = AbsoluteTime[]}, SeedRandom[n]; save[page[n], FileNameJoin[{$docs, "ReferencePages", "Symbols", n <> ".nb"}]]; Print[n, "  ", Round[AbsoluteTime[] - t], " s"]],
    {n, With[{chosen = Select[$CommandLine, KeyExistsQ[pages, #] &]}, If[chosen === {}, Keys[pages], chosen]]}]];
  If[$bad =!= {}, Print["PROBLEMS ", $bad]]; Close[$log]; Print["END"]];

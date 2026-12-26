(* Builds the guide, the tutorial, the release notes and the notebook of examples from the folder documents.
     wolfram -script BuildDocuments.wl [guide tutorial release-notes examples] *)
$libraryOnly = True; Get[FileNameJoin[{DirectoryName[$InputFileName], "BuildReference.wl"}]];
$options = Sequence[TaggingRules -> <|"Paclet" -> $paclet|>];
styles = <|"title:" -> "Title", "subtitle:" -> "Subtitle", "author:" -> "Author", "h:" -> "Section", "p:" -> "Text", "b:" -> "Item", "r:" -> "Reference"|>;
(* consecutive inputs are evaluated in one context, so the document reads as one session *)
document[f_] := Module[{l = documentItems[f], ev, k = 0}, ev = evaluate[Cases[l, {"i:", c_} :> c], f];
   Map[Switch[#[[1]], "i:", k++; ev[[k]], "r:", fullReference[#[[2]], "Reference"], _, Cell[text[#[[2]]], styles[#[[1]]], cid[]]] &, l]];
sections[cells_] := With[{s = Split[Rest[cells], ! MatchQ[#2, Cell[_, "Section", ___]] &]}, open[Prepend[Map[If[MatchQ[First[#], Cell[_, "Section", ___]], open[#], Sequence @@ #] &, s], First[cells]]]];
technote[f_, uri_, words_] := Notebook[{sections[document[f]], metadata["Tech Note", "tutorial/" <> uri, words]}, WindowSize -> {900, 700}, $options, StyleDefinitions -> FrontEnd`FileName[{"Wolfram"}, "TechNotePageStylesExt.nb", CharacterEncoding -> "UTF-8"]];
guideLine[s_] := With[{f = fields[s]}, Cell[TextData[{Cell[BoxData[link[f[[1]]]], "InlineGuideFunction", TaggingRules -> {"PageType" -> "Function"}], " \[LongDash] ", f[[2]]}], "GuideText", cid[]]];
guide[] := Module[{l = documentItems["guide"], s}, s = Split[Drop[l, 2], #2[[1]] =!= "h:" &];
   Notebook[{open[{Cell[l[[1, 2]], "GuideTitle", cid[]], Cell[l[[2, 2]], "GuideAbstract", cid[]]}],
     open[Prepend[Riffle[Map[open[Prepend[Map[guideLine[#[[2]]] &, Rest[#]], Cell[#[[1, 2]], "GuideFunctionsSubsection", cid[]]]] &, s], Cell["\t", "GuideDelimiter", cid[]]], Cell["", "GuideFunctionsSection", cid[]]]],
     open[{Cell["Tech Notes", "GuideTutorialsSection", cid[]], Cell[TextData[ButtonBox["Exploring a Poincar\[EAcute] Section", BaseStyle -> "Link", ButtonData -> "paclet:" <> $paclet <> "/tutorial/ExploringAPoincareSection"]], "GuideTutorial", cid[]],
        Cell[TextData[ButtonBox["PoincareSectionTools Release Notes", BaseStyle -> "Link", ButtonData -> "paclet:" <> $paclet <> "/tutorial/ReleaseNotes"]], "GuideTutorial", cid[]]}],
     open[{Cell["Related Links", "GuideRelatedLinksSection", cid[]], Replace[First[related[""]], Cell[a_, _, o___] :> Cell[a, "GuideRelatedLinks", o]], Replace[Last[related["ClickPoincarePlot2D"]], Cell[a_, _, o___] :> Cell[a, "GuideRelatedLinks", o]]}],
     metadata["Guide", "guide/PoincareSectionTools", {"Poincar\[EAcute] section", "Hamiltonian system", "return map", "periodic orbit", "chaos indicator", "monodromy matrix", "energy surface"}]},
    WindowSize -> {900, 700}, $options, StyleDefinitions -> FrontEnd`FileName[{"Wolfram"}, "GuidePageStylesExt.nb", CharacterEncoding -> "UTF-8"]]];
examples[] := Notebook[{sections[document["examples"]]}, WindowSize -> {980, 860}, ShowCellBracket -> Automatic, WindowTitle -> "PoincareSectionTools: Examples", StyleDefinitions -> "Default.nb"];
make = <|"guide" :> save[guide[], FileNameJoin[{$docs, "Guides", "PoincareSectionTools.nb"}]],
   "tutorial" :> save[technote["tutorial", "ExploringAPoincareSection", {"Poincar\[EAcute] section", "tutorial", "H\[EAcute]non\[Dash]Heiles system", "periodic orbit"}], FileNameJoin[{$docs, "Tutorials", "ExploringAPoincareSection.nb"}]],
   "release-notes" :> save[technote["release-notes", "ReleaseNotes", {"release notes", "version history"}], FileNameJoin[{$docs, "Tutorials", "ReleaseNotes.nb"}]],
   "examples" :> save[examples[], FileNameJoin[{$root, "Examples", "PoincareSectionTools_Examples.nb"}]]|>;
UsingFrontEnd[Scan[(SeedRandom[#]; Print[#, "  ", FileNameTake[make[#]]]) &, With[{c = Select[$CommandLine, KeyExistsQ[make, #] &]}, If[c === {}, Keys[make], c]]]];
If[$bad =!= {}, Print["PROBLEMS ", $bad]]; Close[$log]; Print["END"];

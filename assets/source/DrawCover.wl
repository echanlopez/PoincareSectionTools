(* Draws the emblem and the banner from cover-points.wxf (see MakeCover.wl). *)
dir = DirectoryName[$InputFileName];
pts = Developer`ReadWXFFile[FileNameJoin[{dir, "cover-points.wxf"}]];
r = {{-0.665, 0.665}, {-1.315, 1.315}};
cells[p_] := N[Length[DeleteDuplicates[Floor[90 Transpose[(Transpose[p] - r[[All, 1]])/(r[[All, 2]] - r[[All, 1]])]]]]/Length[p]];
sea = Select[pts, cells[#] >= 0.45 &]; reg = Select[pts, cells[#] < 0.45 &];
spread[p_] := StandardDeviation[p[[All, 1]]]/(r[[1, 2]] - r[[1, 1]]) + StandardDeviation[p[[All, 2]]]/(r[[2, 2]] - r[[2, 1]]);
side[p_] := Which[Max[p[[All, 1]]] < 0.02 && Mean[p[[All, 1]]] < -0.28, 1, Min[p[[All, 1]]] > 0.02, 2, True, 3];
grad = Blend[{{0, RGBColor["#0B3C5D"]}, {0.28, RGBColor["#1F8A8C"]}, {0.55, RGBColor["#E0A526"]}, {0.8, RGBColor["#D9512C"]}, {1, RGBColor["#8E1F3B"]}}, #] &;
colored[ps_, s_] := With[{q = SortBy[ps, spread]}, MapIndexed[{grad[N[(First[#2] - 1)/Max[1, Length[q] - 1]]], AbsolutePointSize[s], Point[#1]} &, q]];
emblem[size_, s_] := Graphics[{{RGBColor["#1B3A57"], AbsolutePointSize[0.72 s], Point /@ sea}, colored[#, s] & /@ Values[GroupBy[reg, side]]}, PlotRange -> r, AspectRatio -> 1, ImageSize -> size, Background -> White, PlotRangePadding -> None, ImagePadding -> 0];
big = Rasterize[emblem[1760, 3.4], "Image", RasterSize -> 1760, Background -> White];
Export[FileNameJoin[{dir, "poincaresectiontools_emblem.png"}], ImageResize[big, 1200, Resampling -> "Lanczos"]];
small = ImageResize[Rasterize[emblem[1840, 6.2], "Image", RasterSize -> 1840, Background -> White], 460, Resampling -> "Lanczos"];
f = "Source Sans Pro";
text = Rasterize[Pane[Column[{Style["PoincareSectionTools", 92, Bold, RGBColor["#264F82"], FontFamily -> f], Style["Poincar\[EAcute] sections of Hamiltonian systems with two degrees of freedom", 38, Italic, GrayLevel[0.28], FontFamily -> f], Spacer[{1, 22}],
      Style["state reconstruction \[CenterDot] return maps \[CenterDot] periodic orbits \[CenterDot] chaos indicators \[CenterDot] saved sessions", 28, GrayLevel[0.42], FontFamily -> f]}, Spacings -> 1.1], {1460, Automatic}], "Image", RasterSize -> 1460, ImageSize -> 1460, Background -> White];
canvas = ConstantImage[White, {2000, 524}];
banner = ImageCompose[ImageCompose[canvas, small, {262, 262}], text, {550 + 730, 262}];
Export[FileNameJoin[{dir, "poincaresectiontools_logo.png"}], banner];
Print[{Length[sea], Length[reg], ImageDimensions[text], ImageDimensions[banner]}];

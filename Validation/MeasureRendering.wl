(* Time to redraw a section after an orbit is added: ListPlot against the primitive Point.
   Both draw the same orbits with the same colors, point size, range, frame and image size, so only the way to build the
   graphics changes. The published function ClickPoincarePlot2D of the Wolfram Function Repository draws with ListPlot.
     wolfram -script MeasureRendering.wl [numbers of orbits] *)
root = DirectoryName[$InputFileName, 2];
Get[FileNameJoin[{root, "PacletSource", "Kernel", "PoincareSectionTools.wl"}]];
sys = PoincareSystem[{x'[t] == px[t], px'[t] == -x[t] - 2 x[t] y[t], y'[t] == py[t], py'[t] == -y[t] - x[t]^2 + y[t]^2}, (px[t]^2 + py[t]^2 + x[t]^2 + y[t]^2)/2 + x[t]^2 y[t] - y[t]^3/3, 1/8, t, x[t], {y[t], py[t]}];
numbers = Replace[Select[Map[Quiet[ToExpression[#]] &, Drop[$ScriptCommandLine, UpTo[1]]], IntegerQ], {} -> {64, 300}];
repetitions = 9;
SeedRandom[1];
sections = Map[Developer`ToPackedArray[N[#["Section"]]] &, PoincareOrbits[sys, RandomPoint[Disk[{0.08, 0.}, 0.4], Max[numbers]], 1000]];
colors = Table[ColorData[97][k], {k, Max[numbers]}];
shared = {PlotRange -> {{-0.5, 0.75}, {-0.55, 0.55}}, Frame -> True, Axes -> False, AspectRatio -> 0.75, ImageSize -> 528};

(* the orbits in s are the ones on the section, with the new one at the end *)
withListPlot[s_] := ListPlot[s, PlotStyle -> Map[Directive[#, AbsolutePointSize[1.6]] &, Take[colors, Length[s]]], Evaluate[shared]];
withListPlotPlain[s_] := ListPlot[s, PlotHighlighting -> None, PlotStyle -> Map[Directive[#, AbsolutePointSize[1.6]] &, Take[colors, Length[s]]], Evaluate[shared]];
withPoint[s_] := Graphics[{AbsolutePointSize[1.6], MapThread[{#1, Point[#2]} &, {Take[colors, Length[s]], s}]}, Evaluate[shared]];

(* median in milliseconds; the orbits change their order in each repetition, so no picture is reused *)
time[f_, n_] := Round[1000. Median[Table[With[{s = RotateLeft[Take[sections, n], k]}, First[AbsoluteTiming[f[s]]]], {k, repetitions}]], 0.1];
kernel[draw_] := Function[s, ToBoxes[draw[s]]];
screen[draw_] := Function[s, Rasterize[draw[s], "Image"]];

Print["Wolfram Language ", $Version];
Print["median of ", repetitions, " repetitions, in milliseconds"];
UsingFrontEnd[
  Rasterize[withPoint[Take[sections, 2]]]; Rasterize[withListPlot[Take[sections, 2]]];
  Do[Print["\n", n, " orbits, ", Total[Map[Length, Take[sections, n]]], " crossings"];
    Print["                                   kernel    kernel and screen"];
    Scan[Print["  ", StringPadRight[#[[1]], 32], StringPadLeft[ToString[time[kernel[#[[2]]], n]], 7], StringPadLeft[ToString[time[screen[#[[2]]], n]], 14]] &,
      {{"ListPlot", withListPlot}, {"ListPlot, no highlighting", withListPlotPlain}, {"Point", withPoint}}];
    Print["  empty frame", StringPadLeft[ToString[time[screen[Graphics[{}, Evaluate[shared]] &], n]], 41]], {n, numbers}]];
Print["END"];

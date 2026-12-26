(* Cover of PoincareSectionTools: Poincare section x = 0 of the swing-spring at energy 0.84 in the plane (z, pz).
   Reproducible and independent of the paclet. Run with: wolframscript -file MakeCover.wl *)
dir = DirectoryName[$InputFileName];
energy = 0.84; tmax = 3000;
h[x_, px_, z_, pz_] := (px^2 + pz^2)/2 + z + 2 (3/4 - Sqrt[x^2 + (z - 1)^2])^2 - 1/8;
rhs = {px[t], x[t] (-4 + 3/Sqrt[x[t]^2 + (z[t] - 1)^2]), pz[t], 3 - 3/Sqrt[x[t]^2 + (z[t] - 1)^2] + (-4 + 3/Sqrt[x[t]^2 + (z[t] - 1)^2]) z[t]};
orbit[{z0_, pz0_}, T_] := Module[{k = 2 (energy - h[0, 0, z0, pz0])},
   If[k <= 0, Return[Nothing]];
   Reap[NDSolve[{Thread[{x'[t], px'[t], z'[t], pz'[t]} == rhs], x[0] == 0, px[0] == Sqrt[k], z[0] == z0, pz[0] == pz0,
        WhenEvent[x[t] == 0, Sow[{z[t], pz[t]}]]}, {}, {t, 0, T}, MaxSteps -> Infinity, MaxStepSize -> 0.1,
       Method -> {"ExplicitRungeKutta", "DifferenceOrder" -> 8}, PrecisionGoal -> 12, AccuracyGoal -> 12]][[2, 1]]];
seeds = Join[Table[{v, 0.}, {v, -0.645, 0.645, 0.0215}], Table[{-0.17, v}, {v, 0.60, 1.02, 0.035}], Table[{-0.21, v}, {v, 0.62, 1.0, 0.076}],
   Table[{0.35 + 0.02 k, 0.33 + 0.02 k}, {k, -2, 2}], Table[{-0.44, v}, {v, 0.40, 0.56, 0.04}], Table[{0.002, v}, {v, 0.1, 1.25, 0.12}]];
LaunchKernels[6]; DistributeDefinitions[h, rhs, orbit, energy, tmax];
pts = ParallelMap[Developer`ToPackedArray[N[orbit[#, tmax]]] &, seeds, Method -> "FinestGrained"];
Developer`WriteWXFFile[FileNameJoin[{dir, "cover-points.wxf"}], pts];
Print[Length[pts], " orbits, ", Total[Length /@ pts], " points"];

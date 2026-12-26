(* definitions that several examples repeat, so that each example can be evaluated by itself *)
<|
"@HH" -> "t: Define the H\[EAcute]non\[Dash]Heiles system at the energy $1/8$:
i: hh = PoincareSystem[{x'[t] == px[t], px'[t] == -x[t] - 2 x[t] y[t],
    y'[t] == py[t], py'[t] == -y[t] - x[t]^2 + y[t]^2},
   (px[t]^2 + py[t]^2 + x[t]^2 + y[t]^2)/2 + x[t]^2 y[t] - y[t]^3/3,
   1/8, t, x[t], {y[t], py[t]}];",
"@SSCODE" -> "i: r = Sqrt[x[t]^2 + (z[t] - 1)^2];
swing = PoincareSystem[{x'[t] == px[t], px'[t] == x[t] (-4 + 3/r),
    z'[t] == pz[t], pz'[t] == 3 - 3/r + (-4 + 3/r) z[t]},
   (px[t]^2 + pz[t]^2)/2 + z[t] + 2 (3/4 - r)^2 - 1/8, 0.84, t, x[t], {z[t], pz[t]}];",
"@FLCODE" -> "i: {m1, m2, m3} = {1, 3, 2}; {l1, l2, l3} = {1, 2, 3};
w = {d3, d1 + d3, d1 + d2 + d3};
lagrangian = (l1^2 (m1 + m2 + m3) w[[1]]^2 + l2^2 m2 w[[2]]^2 + l3^2 m3 w[[3]]^2)/2 +
   l1 l2 m2 Cos[a1[t]] w[[1]] w[[2]] + l1 l3 m3 Cos[a1[t] + a2[t]] w[[1]] w[[3]];
h = Simplify[{p1[t], p2[t], 1} . Inverse[D[lagrangian, {{d1, d2, d3}, 2}]] . {p1[t], p2[t], 1}/2];
flail = PoincareSystem[{a1'[t] == D[h, p1[t]], a2'[t] == D[h, p2[t]],
    p1'[t] == -D[h, a1[t]], p2'[t] == -D[h, a2[t]]}, h, 0.011, t, Sin[a1[t]], {a2[t], p2[t]},
   \"SectionCondition\" -> Cos[a1[t]] > 0 && a1'[t] > 0, \"ProjectionPeriods\" -> {2 Pi, None},
   \"ProjectionRange\" -> {{-0.6 Pi, 0.6 Pi}, {0.15, 0.65}}];",
"@INDOPT" -> "opt: \"IndicatorPrecisionGoal\" | 10 | goals of the integration
opt: \"IndicatorTime\" | Automatic | time of the integration; the final time of the orbit by default
opt: \"IntegrationMethod\" | Automatic | method given to NDSolve
opt: MaxStepSize | Automatic | maximum size of each step
opt: WorkingPrecision | Automatic | precision of the integration"
|>

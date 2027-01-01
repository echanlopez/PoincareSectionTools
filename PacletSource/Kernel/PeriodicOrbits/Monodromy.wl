(* ::Package:: *)
(* Monodromy: the Jacobian matrix of the iterated return map from the variational equations, periodic orbits by damped
   Newton iterations, and two validations of the matrix.
     DP^j = pi (1 - X g^T/(g.X)) Phi(t_j) L
   with the flow Jacobian Phi, the lift derivative L, the field X, the gradient g of the section and the projection pi. *)

BeginPackage["EChanLopez`PoincareSectionTools`PeriodicOrbits`Monodromy`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`System`",
   "EChanLopez`PoincareSectionTools`Core`Reconstruction`", "EChanLopez`PoincareSectionTools`Core`Integration`", "EChanLopez`PoincareSectionTools`Core`OrbitData`",
   "EChanLopez`PoincareSectionTools`PeriodicOrbits`Stability`", "EChanLopez`PoincareSectionTools`PeriodicOrbits`Candidates`"}];

{refine, $refinementOptions, refinementSettings, distinctOrbits};

Begin["`Private`"];

$integration = {"IntegrationMethod" -> Automatic, MaxStepSize -> Automatic, WorkingPrecision -> Automatic};
$refinementOptions = Join[{"NewtonTolerance" -> 10^-10, "MaxNewtonIterations" -> 30, "PeriodTolerance" -> 10^-6, "TransversalityTolerance" -> 10^-6, "VariationalPrecisionGoal" -> 12}, $stabilityOptions, $integration];
Options[PoincarePeriodicOrbits] = Join[$candidateOptions, {"InitialBranch" -> Automatic}, $refinementOptions];
Options[PoincareMonodromyMatrix] = Join[{"InitialBranch" -> Automatic, "VariationalPrecisionGoal" -> 12, "TransversalityTolerance" -> 10^-6}, $integration];
Options[PoincareMonodromyValidation] = {Method -> "ToleranceRefinement"};
Scan[Function[h, defineObjectMessages[h]; defineReconstructionMessages[h]], {PoincarePeriodicOrbits, PoincareMonodromyMatrix, PoincareMonodromyValidation}];
Scan[defineMessages[#, {"period" -> "The period `1` must be a positive integer.", "porbit" -> "`1` is not a verified periodic orbit."}] &, {PoincarePeriodicOrbits, PoincareMonodromyMatrix, PoincareMonodromyValidation}];

(* the options of a refinement and the settings of its integrations, inherited from the orbit where there is one *)
refinementSettings[o_, base_] := (
  Scan[require[realQ[o[#]] && o[#] > 0, #, o[#]] &, Intersection[Keys[o], {"NewtonTolerance", "PeriodTolerance", "TransversalityTolerance", "ParabolicTolerance", "SymplecticTolerance", "VariationalPrecisionGoal"}]];
  If[KeyExistsQ[o, "MaxNewtonIterations"], require[IntegerQ[o["MaxNewtonIterations"]] && o["MaxNewtonIterations"] >= 0, "MaxNewtonIterations", o["MaxNewtonIterations"]]];
  Append[o, "Settings" -> inheritedSettings[base, o, o["VariationalPrecisionGoal"]]]);
prec[o_] := o["Settings"][WorkingPrecision];

(* ---- the first k returns of a point ---- *)
returns[sys_, b_, k_, s0_, w0_, guess_, o_] := Module[{lift, x0, L, T, run, sel, F = runtime[sys]["Field"], c = sys["Section"]["Index"], DP = runtime[sys]["ProjectionJacobian"], xs, phi, X, margin, tries = 0, stop},
  stop[s_] := Return[<|"Status" -> s, "Point" -> b|>, Module];
  lift = orientedLift[sys, b, s0, w0, prec[o]];
  If[lift["Status"] =!= "Lifted", stop[lift["Status"]]];
  x0 = lift["State"]; L = liftDerivative[sys, x0];
  If[MissingQ[L], stop["SingularLift"]];
  T = If[NumericQ[guess] && guess > 0, 1.25 guess + 1, 10. k];
  While[True,
    run = integrateVariational[sys, x0, T, o["Settings"]];
    sel = Select[Range[Length[run["Times"]]], With[{s = run["States"][[#]]}, Sign[(F @@ s)[[c]]] == s0 && conditionQ[sys, s]] &];
    If[Length[sel] >= k, Break[]];
    If[run["Status"] === "IntegrationFailure", stop["IntegrationFailure"]];
    If[++tries > 6, stop["NoReturn"]];
    T = 2 T];
  sel = Take[sel, k]; xs = run["States"][[sel]]; phi = run["Jacobians"][[sel]]; X = Map[F @@ # &, xs];
  margin = Min[Map[Abs[#[[c]]]/Norm[#] &, Prepend[X, F @@ x0]]];
  If[margin < o["TransversalityTolerance"], stop["LostTransversality"]];
  <|"Status" -> "Returned", "Point" -> b, "Orientation" -> s0, "InitialState" -> x0, "LiftDerivative" -> L, "Times" -> run["Times"][[sel]], "States" -> xs, "Points" -> projected[sys, xs], "FlowJacobians" -> phi,
    "MapJacobians" -> MapThread[(DP @@ #3) . (IdentityMatrix[4] - Outer[Times, #2, UnitVector[4, c]]/#2[[c]]) . #1 . L &, {phi, X, xs}], "Transversality" -> margin|>];

(* ---- damped Newton iterations for P^k(z) = z ---- *)
refine[sys_, z0_, k_, s0_, w0_, guess_, o_, source_] := Module[{z = If[prec[o] === MachinePrecision, N[z0], SetPrecision[z0, prec[o]]], r, r2, F, res, hist = {}, A, sv, step, lam, ok, status, it = 0, last = None},
  r = returns[sys, z, k, s0, w0, guess, o];
  If[r["Status"] =!= "Returned", Return[rejected[r["Status"], z, k, hist, it, source]]];
  While[True,
    F = wrap[sys, r["Points"][[k]] - z]; res = Norm[F]; AppendTo[hist, res];
    If[res < o["NewtonTolerance"], status = "Converged"; Break[]];
    If[it >= o["MaxNewtonIterations"], status = "NotConverged"; Break[]];
    A = r["MapJacobians"][[k]] - IdentityMatrix[2];
    sv = SingularValueList[A, Tolerance -> 0];
    If[Length[sv] < 2 || Min[sv] <= 10^-12 Max[1, Max[sv]], status = "SingularNewtonMatrix"; Break[]];
    step = -LinearSolve[A, F]; lam = 1; ok = False;
    Do[r2 = returns[sys, z + lam step, k, s0, r["InitialState"][[sys["LiftIndex"]]], r["Times"][[k]], o];
      If[r2["Status"] === "Returned", If[Norm[wrap[sys, r2["Points"][[k]] - (z + lam step)]] < res, ok = True; Break[]], last = r2["Status"]];
      lam = lam/2, {10}];
    If[! ok, status = If[last === None, "NoDescent", last]; Break[]];
    z = z + lam step; r = r2; it++];
  If[status =!= "Converged", rejected[status, z, k, hist, it, source], assemble[sys, r, k, hist, it, o, source]]];

rejected[status_, z_, k_, hist_, it_, source_] := <|"Type" -> "PoincarePeriodicOrbit", "Status" -> status, "Reliability" -> "Undetermined", "Point" -> z, "RequestedPeriod" -> k, "NewtonHistory" -> hist, "NewtonIterations" -> it, "Source" -> source|>;

(* the intermediate returns give the minimal period; a smaller one is refined again, so the matrix always belongs to it *)
assemble[sys_, r_, k_, hist_, it_, o_, source_] := Module[{z = r["Point"], d, m, M, Phi, form, st, flow},
  d = Table[Norm[wrap[sys, r["Points"][[j]] - z]], {j, k - 1}];
  m = SelectFirst[Range[k - 1], d[[#]] < o["PeriodTolerance"] &, k];
  If[m < k, Return[If[Divisible[k, m], refine[sys, z, m, r["Orientation"], r["InitialState"][[sys["LiftIndex"]]], r["Times"][[m]], o, source], rejected["PeriodInconsistent", z, k, hist, it, source]]]];
  M = r["MapJacobians"][[k]]; Phi = r["FlowJacobians"][[k]]; form = inducedForm[sys, r["LiftDerivative"]];
  st = stability[M, form, o]; flow = Eigenvalues[Phi];
  Join[<|"Type" -> "PoincarePeriodicOrbit", "Status" -> "Verified", "Reliability" -> "NumericallyValidated", "Period" -> k, "RequestedPeriod" -> source["RequestedPeriod"], "Orientation" -> r["Orientation"],
     "Points" -> Prepend[Most[r["Points"]], z], "States" -> Prepend[Most[r["States"]], r["InitialState"]], "Time" -> r["Times"][[k]], "ReturnTimes" -> Differences[Prepend[r["Times"], 0]],
     "MonodromyMatrix" -> M, "FlowMonodromyMatrix" -> Phi, "InducedForm" -> form|>, st,
    <|"FlowMultipliers" -> flow, "FlowMultiplierDiscrepancy" -> Max[Map[Min[Abs[flow - #]] &, st["Multipliers"]]], "NewtonResidual" -> Last[hist], "NewtonIterations" -> it, "NewtonHistory" -> hist,
      "DivisorDistances" -> AssociationMap[d[[#]] &, Most[Divisors[k]]], "Transversality" -> r["Transversality"], "EnergyError" -> energyError[sys, Prepend[r["States"], r["InitialState"]]],
      "System" -> sys, "Options" -> o, "Source" -> source, "Provenance" -> <|"System" -> sys["ID"], "Options" -> KeyDrop[o, "Settings"]|>|>]];

(* two orbits are the same cycle if the period agrees and a point of one lies on the other *)
sameQ[a_, b_, tol_] := a["Period"] == b["Period"] && a["Orientation"] == b["Orientation"] && Min[Map[Norm[wrap[a["System"], # - First[a["Points"]]]] &, b["Points"]]] < tol;
distinctOrbits[l_, tol_] := DeleteDuplicates[l, sameQ[#1, #2, tol] &];
collect[tries_, prov_, o_] := With[{ok = Select[tries, periodicOrbitQ]}, <|"Type" -> "PoincarePeriodicOrbits", "Status" -> If[ok === {}, "NoneFound", "Found"], "Reliability" -> If[ok === {}, "Undetermined", "NumericallyValidated"],
    "Orbits" -> distinctOrbits[ok, 100 o["PeriodTolerance"]], "Rejected" -> Select[tries, ! periodicOrbitQ[#] &], "Provenance" -> prov|>];

(* ---- public functions ---- *)
values[head_, opts_] := (checkOptions[head, opts]; optionValues[head, opts]);
options[opts_] := Module[{o = values[PoincarePeriodicOrbits, opts]}, checkCandidateOptions[o]; If[! branchQ[o["InitialBranch"]], fail["branch", {o["InitialBranch"]}]]; o];
refineCandidates[c_, o_] := With[{s = refinementSettings[KeyTake[o, Keys[$refinementOptions]], c["Settings"]]},
   collect[Map[refine[c["System"], #["Point"], #["Period"], #["Orientation"], #["LiftValue"], #["ReturnTime"], s, <|"Source" -> "Candidate", "RequestedPeriod" -> #["Period"], "Candidate" -> #|>] &, c["Candidates"]], Append[c["Provenance"], "Options" -> o], o]];
fromOrbit[opts_][orbit_] := With[{o = options[opts]}, refineCandidates[candidates[orbit, KeyTake[o, Keys[$candidateOptions]]], o]];

checkGuess[sys_, b_, k_] := (If[! systemQ[sys], fail["sys", {Short[sys]}]]; If[! realVectorQ[b, 2], fail["point", {b}]]; If[! (IntegerQ[k] && k >= 1), fail["period", {k}]]);
start[sys_, b_, branch_] := reconstruct[sys, b, branch, "All", MachinePrecision];

PoincarePeriodicOrbits[c : <|___, "Type" -> "PoincarePeriodicOrbitCandidates", ___|>, opts : OptionsPattern[]] := catchFor[PoincarePeriodicOrbits, refineCandidates[c, options[{opts}]]];
PoincarePeriodicOrbits[sys_, {b : {_, _}, k_}, opts : OptionsPattern[]] := catchFor[PoincarePeriodicOrbits, Module[{o = options[{opts}], l, src = <|"Source" -> "Point", "RequestedPeriod" -> k, "Point" -> b|>},
   checkGuess[sys, b, k];
   l = start[sys, b, o["InitialBranch"]];
   collect[{If[l["Status"] === "Lifted", refine[sys, b, k, Sign[l["SectionRate"]], l["State"][[sys["LiftIndex"]]], None, refinementSettings[KeyTake[o, Keys[$refinementOptions]], None], src],
       rejected[l["Status"], b, k, {}, 0, src]]}, <|"System" -> sys["ID"], "Options" -> o|>, o]]];
PoincarePeriodicOrbits[sys_?systemQ, orbit_, opts : OptionsPattern[]] := forOrbits[PoincarePeriodicOrbits, sys, orbit, fromOrbit[{opts}]];
PoincarePeriodicOrbits[l : {__Association}, opts : OptionsPattern[]] := Map[PoincarePeriodicOrbits[#, opts] &, l];
PoincarePeriodicOrbits[orbit_, opts : OptionsPattern[]] := forOrbits[PoincarePeriodicOrbits, None, orbit, fromOrbit[{opts}]];

(* the matrix exists at any point that returns, also if the point is not periodic *)
matrixResult[status_, a_, prov_] := Join[<|"Type" -> "PoincareMonodromyMatrix", "Status" -> status, "Reliability" -> If[status === "Computed", "Estimated", "Undetermined"], "Matrix" -> Missing[status], "FlowMatrix" -> Missing[status], "InducedForm" -> Missing[status],
    "Point" -> Missing[status], "Image" -> Missing[status], "Time" -> Missing[status], "ClosingDistance" -> Missing[status], "Transversality" -> Missing[status]|>, a, <|"Provenance" -> prov|>];
PoincareMonodromyMatrix[sys_, b_, k_, opts : OptionsPattern[]] := catchFor[PoincareMonodromyMatrix, Module[{o = values[PoincareMonodromyMatrix, {opts}], l, r, s, prov},
   checkGuess[sys, b, k];
   If[! branchQ[o["InitialBranch"]], fail["branch", {o["InitialBranch"]}]];
   s = refinementSettings[o, None]; prov = <|"System" -> sys["ID"], "Options" -> o|>;
   l = start[sys, b, o["InitialBranch"]];
   If[l["Status"] =!= "Lifted", Return[matrixResult[l["Status"], <|"Point" -> b|>, prov], Module]];
   r = returns[sys, If[prec[s] === MachinePrecision, N[b], SetPrecision[b, prec[s]]], k, Sign[l["SectionRate"]], l["State"][[sys["LiftIndex"]]], None, s];
   If[r["Status"] =!= "Returned", Return[matrixResult[r["Status"], <|"Point" -> b|>, prov], Module]];
   matrixResult["Computed", <|"Matrix" -> r["MapJacobians"][[k]], "FlowMatrix" -> r["FlowJacobians"][[k]], "InducedForm" -> inducedForm[sys, r["LiftDerivative"]], "Point" -> b, "Image" -> r["Points"][[k]],
      "Time" -> r["Times"][[k]], "ClosingDistance" -> Norm[wrap[sys, r["Points"][[k]] - b]], "Transversality" -> r["Transversality"]|>, prov]]];
PoincareMonodromyMatrix[p_, OptionsPattern[]] := catchFor[PoincareMonodromyMatrix,
   If[! periodicOrbitQ[p], fail["porbit", {Short[p]}]];
   Append[matrixResult["Computed", <|"Matrix" -> p["MonodromyMatrix"], "FlowMatrix" -> p["FlowMonodromyMatrix"], "InducedForm" -> p["InducedForm"], "Point" -> First[p["Points"]], "Image" -> First[p["Points"]], "Time" -> p["Time"],
      "ClosingDistance" -> p["NewtonResidual"], "Transversality" -> p["Transversality"]|>, p["Provenance"]], "Reliability" -> p["Reliability"]]];

(* ---- validation ----
   "ToleranceRefinement": the orbit is refined again with several goals, and the matrices must converge. The reference uses a goal
   above the one of the orbits and half of their maximum step, so it is never the computation that is validated.
   "FiniteDifferences": central differences of P^k with two steps and Richardson extrapolation, without variational equations. *)
$goals = {6, 8, 10, 12}; $referenceGoal = 13;
$step = 10.^-5;
PoincareMonodromyValidation[p_, opts : OptionsPattern[]] := catchFor[PoincareMonodromyValidation, Module[{m = values[PoincareMonodromyValidation, {opts}][Method], r, ref, M, ok},
   If[! periodicOrbitQ[p], fail["porbit", {Short[p]}]];
   require[MemberQ[{"ToleranceRefinement", "FiniteDifferences"}, m], Method, m];
   M = p["MonodromyMatrix"];
   r = If[m === "FiniteDifferences", differences[p], refinements[p]]; ref = r["Reference"]; ok = MatrixQ[ref, NumberQ];
   <|"Type" -> "PoincareMonodromyValidation", "Status" -> If[ok, "Computed", r["Status"]], "Reliability" -> If[ok, "NumericallyValidated", "Undetermined"], "Method" -> m, "Matrix" -> M, "ReferenceMatrix" -> ref,
     "AbsoluteDifference" -> If[ok, Max[Abs[ref - M]], Missing[r["Status"]]], "RelativeDifference" -> If[ok, Norm[ref - M]/Norm[M], Missing[r["Status"]]], "TraceDifference" -> If[ok, Abs[Tr[ref - M]], Missing[r["Status"]]],
     "EstimatedError" -> r["Error"], "Levels" -> r["Levels"], "Provenance" -> <|"System" -> p["System"]["ID"], "Options" -> <|Method -> m|>|>|>]];

level[parameter_, m_, ref_] := <|"Parameter" -> parameter, "Trace" -> Tr[m], "MatrixError" -> Max[Abs[m - ref]]|>;
again[p_, goal_, factor_ : 1] := With[{o = p["Options"], sys = p["System"]}, refine[sys, First[p["Points"]], p["Period"], p["Orientation"], First[p["States"]][[sys["LiftIndex"]]], p["Time"],
    Join[o, <|"VariationalPrecisionGoal" -> goal, "NewtonTolerance" -> Max[10.^(2 - goal), 10.^-13], "Settings" -> Join[o["Settings"], <|AccuracyGoal -> goal, PrecisionGoal -> goal|>, With[{h = o["Settings"][MaxStepSize]}, If[factor =!= 1 && NumericQ[h] && 0 < h < Infinity, <|MaxStepSize -> factor h|>, <||>]]]|>], p["Source"]]];
refinements[p_] := Module[{runs = Append[Map[again[p, #] &, $goals], again[p, $referenceGoal, 1/2]], ms},
  If[! AllTrue[runs, periodicOrbitQ[#] && #["Period"] == p["Period"] &], Return[<|"Status" -> "NotConverged", "Reference" -> Missing["NotConverged"], "Error" -> Missing["NotConverged"], "Levels" -> {}|>]];
  ms = Lookup[runs, "MonodromyMatrix"];
  <|"Status" -> "Computed", "Reference" -> Last[ms], "Error" -> Max[Abs[ms[[-1]] - ms[[-2]]]], "Levels" -> MapThread[level[#1, #2, Last[ms]] &, {Append[$goals, $referenceGoal], ms}]|>];
differences[p_] := Module[{sys = p["System"], k = p["Period"], z = First[p["Points"]], w = First[p["States"]][[p["System"]["LiftIndex"]]], s = p["Options"]["Settings"], img, jac, d1, d2, R},
  img[b_] := Module[{l = orientedLift[sys, b, p["Orientation"], w, s[WorkingPrecision]], run, sel},
    If[l["Status"] =!= "Lifted", Return[$Failed, Module]];
    run = integrate[sys, l["State"], {0, 1.25 p["Time"] + 1}, s];
    sel = Select[Range[Length[run["Times"]]], Sign[run["SectionRates"][[#]]] == p["Orientation"] && conditionQ[sys, run["States"][[#]]] &];
    If[Length[sel] < k, $Failed, projected[sys, run["States"][[sel[[k]]]]]]];
  jac[h_] := With[{c = Map[{img[z + h #], img[z - h #]} &, IdentityMatrix[2]]}, If[FreeQ[c, $Failed], Transpose[Map[wrap[sys, #[[1]] - #[[2]]]/(2 h) &, c]], $Failed]];
  {d1, d2} = {jac[$step], jac[$step/2]};
  If[! FreeQ[{d1, d2}, $Failed], Return[<|"Status" -> "NoReturn", "Reference" -> Missing["NoReturn"], "Error" -> Missing["NoReturn"], "Levels" -> {}|>]];
  R = (4 d2 - d1)/3;
  <|"Status" -> "Computed", "Reference" -> R, "Error" -> Max[Abs[d2 - d1]]/3, "Levels" -> {level[$step, d1, R], level[$step/2, d2, R]}|>];

End[];
EndPackage[];

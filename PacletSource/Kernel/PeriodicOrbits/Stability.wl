(* ::Package:: *)
(* Stability: classification of a periodic orbit from the Jacobian matrix of the return map. The return map preserves
   the induced form Omega, so at a fixed point M^T Omega M = Omega, det M = 1 and the trace decides. The trace is used
   only after this identity has been checked. Residue (2 - tr)/4: Greene, J. Math. Phys. 20 (1979) 1183. *)

BeginPackage["EChanLopez`PoincareSectionTools`PeriodicOrbits`Stability`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Core`OrbitData`"}];

{stability, $stabilityOptions, periodicOrbitQ};

Begin["`Private`"];

$stabilityOptions = {"ParabolicTolerance" -> 10^-6, "SymplecticTolerance" -> 10^-6};
Options[PoincarePeriodicOrbitStability] = $stabilityOptions;
defineObjectMessages[PoincarePeriodicOrbitStability];
defineMessages[PoincarePeriodicOrbitStability, {"matrix" -> "`1` must be a verified periodic orbit, or a real 2 x 2 matrix and the induced form."}];

periodicOrbitQ[p_] := AssociationQ[p] && Lookup[p, "Type"] === "PoincarePeriodicOrbit" && Lookup[p, "Status"] === "Verified";
matrixQ[m_] := MatrixQ[m, realQ] && Dimensions[m] === {2, 2};
options[opts_] := Module[{o}, checkOptions[PoincarePeriodicOrbitStability, opts]; o = optionValues[PoincarePeriodicOrbitStability, opts];
  Scan[require[realQ[o[#]] && o[#] > 0, #, o[#]] &, Keys[$stabilityOptions]]; o];

PoincarePeriodicOrbitStability[l : {__Association}, opts : OptionsPattern[]] := Map[PoincarePeriodicOrbitStability[#, opts] &, l];
PoincarePeriodicOrbitStability[p_, opts : OptionsPattern[]] := catchFor[PoincarePeriodicOrbitStability, Module[{o = options[{opts}]},
   If[! periodicOrbitQ[p], fail["matrix", {Short[p]}]];
   finish[stability[p["MonodromyMatrix"], p["InducedForm"], o], o, p["System"]["ID"]]]];
PoincarePeriodicOrbitStability[m_?MatrixQ, form_, opts : OptionsPattern[]] := catchFor[PoincarePeriodicOrbitStability, Module[{o = options[{opts}]},
   If[! (matrixQ[m] && (matrixQ[form] || MissingQ[form])), fail["matrix", {m}]];
   finish[stability[N[m], If[MissingQ[form], form, N[form]], o], o, Missing["NotAvailable"]]]];
finish[s_, o_, id_] := Join[<|"Type" -> "PoincarePeriodicOrbitStability", "Status" -> "Computed", "Reliability" -> If[s["Basis"] === "SymplecticTrace", "NumericallyValidated", "Estimated"]|>, s, <|"Provenance" -> <|"System" -> id, "Options" -> o|>|>];

stability[M_, form_, o_] := Module[{tr = Tr[M], eig, vec, rho, defect = Missing["NotAvailable"], basis = "EigenvalueModuli", note = None, tol = o["ParabolicTolerance"], cls, stab, mods, rot},
  {eig, vec} = Eigensystem[M];
  Which[
    ! MatrixQ[form], note = "NoInducedForm",
    Abs[rho = form[[1, 2]]] <= 10^-10, note = "DegenerateChart",
    True, defect = Max[Abs[Transpose[M] . form . M - form]]/Abs[rho];
      If[defect <= o["SymplecticTolerance"], basis = "SymplecticTrace", note = "SymplecticDefect"]];
  If[basis === "SymplecticTrace",
    cls = Which[tr - 2 > tol, "Hyperbolic", tr + 2 < -tol, "InverseHyperbolic", Abs[tr - 2] <= tol, "Parabolic", Abs[tr + 2] <= tol, "InverseParabolic", True, "Elliptic"];
    stab = Switch[cls, "Elliptic", "LinearlyStable", "Hyperbolic" | "InverseHyperbolic", "Unstable", _, "Marginal"],
    mods = Abs[eig]; cls = Missing["UnverifiedSymplecticStructure"];
    stab = Which[Max[mods] > 1 + tol, "Unstable", Max[mods] < 1 - tol, "Contracting", True, "Marginal"]];
  rot = If[cls === "Elliptic", Sign[rho M[[2, 1]]] ArcCos[tr/2]/(2 Pi), Missing["NotElliptic"]];
  <|"Classification" -> cls, "LinearStability" -> stab, "Basis" -> basis, "Note" -> note, "Trace" -> tr, "Determinant" -> Det[M], "GreeneResidue" -> (2 - tr)/4,
    "RotationNumber" -> rot, "Multipliers" -> eig, "Eigenvectors" -> vec, "SymplecticDefect" -> defect|>];

End[];
EndPackage[];
